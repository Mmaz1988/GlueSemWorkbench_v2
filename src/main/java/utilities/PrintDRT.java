package utilities;

import java.io.*;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.*;
import java.util.logging.Level;
import java.util.logging.Logger;
import java.util.logging.StreamHandler;

public class PrintDRT {

    private final static Logger LOGGER = Logger.getLogger(PrintDRT.class.getName());

    static {
        ConsoleLogging.attachConsole(LOGGER);
    }


    private static String stderrNote(CharSequence stderr) {
        String text = stderr == null ? "" : stderr.toString().trim();
        // On lines of its own: the first line says what failed, the rest is Prolog's detail.
        return text.isEmpty() ? "" : System.lineSeparator() + text;
    }

    /** The solutions as Prolog DRSs, one per solution, "####"-separated. Fails, with Prolog's
     *  own error, when Prolog cannot render them: an unrendered solution must never stand in
     *  for its DRS (inference reads it as the reading and finds no DRS in it). */
    public static List<String> printDRT(List<String> solutions, Boolean resolveDrs) {
        LOGGER.info("Pretty printing DRT structures ...");
        List<String> drtSolutions = new ArrayList<>();

        // A directory of its own per call: one fixed gswb_resources/tmp, deleted and recreated by
        // every render, let concurrent requests remove each other's files mid-run.
        File tmpDir;
        try {
            Path base = Paths.get("gswb_resources", "tmp");
            Files.createDirectories(base);
            tmpDir = Files.createTempDirectory(base, "drt-").toFile();
        } catch (IOException e) {
            throw new UncheckedIOException("Could not create a directory for the DRT rendering", e);
        }
        LOGGER.fine("Created temporary directory: " + tmpDir.getAbsolutePath());

        File gswbFile = new File(tmpDir, "gswbFile.txt");
        File drtOutputFile = new File(tmpDir, "drtOutputFile.txt");

        try (BufferedWriter writer = new BufferedWriter(new FileWriter(gswbFile))) {
            for (String solution : solutions) {
                writer.write(solution);
                writer.newLine();
            }
        } catch (IOException e) {
            LOGGER.warning("Failed to write DRT input file: " + e.getMessage());
            throw new RuntimeException(e);
        }

        //Create output file
        try {
            if (drtOutputFile.createNewFile()) {
                LOGGER.fine("DRT output file created successfully: " + drtOutputFile.getAbsolutePath());
            } else {
                LOGGER.warning("DRT output file already exists: " + drtOutputFile.getAbsolutePath());
            }
        } catch (IOException e) {
            LOGGER.warning("An error occurred while creating the DRT output file: " + e.getMessage());
            throw new RuntimeException(e);
        }

        String[] command = {
                "swipl",
                "-q",
                "-f", "gswb_resources/lambdaDRT.pl",
                "-t", "main.",
                "--",
                gswbFile.getAbsolutePath(),
                drtOutputFile.getAbsolutePath(),
                resolveDrs.toString().toLowerCase()
        };

        ProcessBuilder processBuilder = new ProcessBuilder(command);
        processBuilder.redirectErrorStream(false);

        StringBuilder prettyDRT = new StringBuilder();
        StringBuilder errorOutput = new StringBuilder();

        try {
            LOGGER.info("Executing Prolog to pretty print DRT...");
            Process process = processBuilder.start();
            // No input: a Prolog error then ends the run instead of opening the interactive
            // debugger, which waited for an answer until the timeout below killed it and the
            // error itself was lost.
            process.getOutputStream().close();

            Thread stdoutThread = new Thread(() -> {
                try (BufferedReader reader = new BufferedReader(
                        new InputStreamReader(process.getInputStream()))) {
                    String line;
                    while ((line = reader.readLine()) != null) {
                        prettyDRT.append(line).append(System.lineSeparator());
                    }
                } catch (IOException e) {
                    if (process.isAlive()) {
                        LOGGER.warning("Error reading stdout: " + e.getMessage());
                    } else {
                        LOGGER.fine("stdout stream closed after process termination.");
                    }
                }
            });

            Thread stderrThread = new Thread(() -> {
                try (BufferedReader reader = new BufferedReader(
                        new InputStreamReader(process.getErrorStream()))) {
                    String line;
                    while ((line = reader.readLine()) != null) {
                        errorOutput.append(line).append(System.lineSeparator());
                    }
                } catch (IOException e) {
                    if (process.isAlive()) {
                        LOGGER.warning("Error reading stderr: " + e.getMessage());
                    } else {
                        LOGGER.fine("stderr stream closed after process termination.");
                    }
                }
            });

            stdoutThread.start();
            stderrThread.start();

            ExecutorService executor = Executors.newSingleThreadExecutor();
            Future<Integer> task = executor.submit(() -> process.waitFor());

            try {
                int exitCode = task.get(5, TimeUnit.SECONDS); // Wait for Prolog to finish

                stdoutThread.join();
                stderrThread.join();

                if (exitCode != 0) {
                    LOGGER.warning("Prolog exited with code " + exitCode);
                    LOGGER.warning("stderr:\n" + errorOutput);
                    throw new IllegalStateException("Prolog could not render the DRS (exit " + exitCode + ")"
                            + stderrNote(errorOutput));
                }

            } catch (TimeoutException e) {
                LOGGER.warning("Prolog process timed out. Killing it...");
                process.destroyForcibly();
                process.waitFor(3, TimeUnit.SECONDS); // Give it time to terminate
                throw new IllegalStateException("Prolog did not finish rendering the DRS within 5 s"
                        + stderrNote(errorOutput));
            } catch (InterruptedException | ExecutionException e) {
                Thread.currentThread().interrupt();
                process.destroyForcibly();
                throw new RuntimeException("Process execution failed", e);
            } finally {
                executor.shutdownNow();
                try {
                    stdoutThread.join();
                    stderrThread.join();
                } catch (InterruptedException ie) {
                    Thread.currentThread().interrupt();
                    LOGGER.warning("Interrupted while joining output threads.");
                }
            }


            if (!prettyDRT.toString().trim().isEmpty()) {
                LOGGER.fine("Using prettyDRT from stdout.");
                drtSolutions.add(prettyDRT.toString());
            } else {
                LOGGER.warning("prettyDRT is empty — attempting to read from output file.");
                if (drtOutputFile.exists() && drtOutputFile.length() > 0) {
                    try (BufferedReader reader = new BufferedReader(new FileReader(drtOutputFile))) {
                        String line;
                        StringBuilder sb = new StringBuilder();
                        while ((line = reader.readLine()) != null) {
                            sb.append(line).append(System.lineSeparator());
                        }
                        drtSolutions.add(sb.toString());
                        LOGGER.fine("Successfully read from output file.");
                    } catch (IOException e) {
                        LOGGER.warning("Failed to read fallback DRT file: " + e.getMessage());
                    }
                } else {
                    LOGGER.warning("DRT output file does not exist or is empty.");
                }
            }
            if (drtSolutions.isEmpty()) {
                throw new IllegalStateException("Prolog rendered no DRS" + stderrNote(errorOutput));
            }

            return drtSolutions;

        } catch (IOException | InterruptedException e) {
            LOGGER.warning("Failed to pretty print DRT structures");
            throw new RuntimeException(e);
        } finally {
            // Clean up temp files
            gswbFile.delete();
            drtOutputFile.delete();
            tmpDir.delete();
        }
    }


}
