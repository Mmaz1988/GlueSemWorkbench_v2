package prover;

import glueSemantics.parser.GlueParser;
import glueSemantics.parser.LexicalEntries;
import main.NaturalDeductionProof;
import main.Settings;
import org.junit.jupiter.api.DynamicTest;
import org.junit.jupiter.api.TestFactory;
import utilities.LexVariableHandler;

import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.stream.Stream;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTimeoutPreemptively;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Pins what both provers derive, so that moving their shared code (clean-up D1) can be checked
 * not to change it: Hepple's readings with their natural-deduction proofs on the toy sets
 * (quantified ones included) and on basic-short, Lev's readings on the toy sets (Lev on
 * basic-short is LevBasicShortTest's). Recorded 2026-12-09 from the provers before D1.
 *
 * Re-record (only on purpose) with {@code mvn test -Dtest=ProverPinTest -Dpin.writeReference=true}.
 */
class ProverPinTest {

    private static final String TOY = "/prover-pin/toy-sets.txt";
    private static final String BASIC_SHORT = "/lev/basic-short-inference.txt";
    private static final String REFERENCE = "/prover-pin/reference.txt";
    private static final Path REFERENCE_SOURCE = Path.of("src/test/resources" + REFERENCE);

    record Run(String label, int prover, List<String> lines) {
        String key() {
            return (prover == Settings.LEV ? "LEV " : "HEPPLE ") + label;
        }
    }

    static List<Run> runs() throws IOException {
        List<Run> out = new ArrayList<>();
        for (LevBasicShortTest.Case c : cases(TOY)) {
            out.add(new Run(c.label(), Settings.HEPPLE, c.lines()));
            out.add(new Run(c.label(), Settings.LEV, c.lines()));
        }
        for (LevBasicShortTest.Case c : cases(BASIC_SHORT)) {
            out.add(new Run(c.label(), Settings.HEPPLE, c.lines()));
        }
        return out;
    }

    @TestFactory
    Stream<DynamicTest> derivationsMatchTheBaseline() throws Exception {
        List<Run> runs = runs();
        if (Boolean.getBoolean("pin.writeReference")) {
            writeReference(runs);
        }
        Map<String, List<String>> reference = readReference();
        return runs.stream().map(run -> DynamicTest.dynamicTest(run.key(), () -> {
            assertTrue(reference.containsKey(run.key()), "no baseline for " + run.key());
            List<String> found = assertTimeoutPreemptively(Duration.ofSeconds(60), () -> derive(run));
            assertEquals(reference.get(run.key()), found, run.key());
        }));
    }

    /** Each reading, sorted, then (Hepple) its full natural-deduction proof; or the exception. */
    static List<String> derive(Run run) {
        LexVariableHandler.resetVars();
        try {
            Settings settings = new Settings();
            settings.setProverType(run.prover());
            settings.setAllowRelaxedGraph(true);
            LexicalEntries entries = new GlueParser(false).parseMeaningConstructorList(run.lines());
            LLProver prover = run.prover() == Settings.LEV
                    ? new LLProver1(settings, new StringBuilder())
                    : new LLProver2(settings, new StringBuilder());
            List<SolutionObject> solutions = new ArrayList<>(prover.searchProof(1, entries, true));
            solutions.sort(Comparator.comparing(so -> so.solution.toString()));
            List<String> out = new ArrayList<>();
            out.add("readings: " + solutions.size());
            for (SolutionObject so : solutions) {
                out.add("reading: " + so.solution);
                if (run.prover() == Settings.HEPPLE) {
                    nonBlank(NaturalDeductionProof.getNaturalDeductionProof(so.solution, Settings.NDFULL), out);
                }
            }
            return out;
        } catch (Exception e) {
            return List.of("exception: " + e.getClass().getSimpleName() + ": " + e.getMessage());
        } finally {
            LexVariableHandler.resetVars();
        }
    }

    private static void nonBlank(String text, List<String> out) {
        Arrays.stream(text.split("\\R")).filter(line -> !line.isBlank()).forEach(out::add);
    }

    private static void writeReference(List<Run> runs) throws Exception {
        StringBuilder out = new StringBuilder();
        for (Run run : runs) {
            out.append("== ").append(run.key()).append('\n');
            derive(run).forEach(line -> out.append(line).append('\n'));
        }
        Files.writeString(REFERENCE_SOURCE, out.toString(), StandardCharsets.UTF_8);
        throw new IllegalStateException("baseline re-recorded to " + REFERENCE_SOURCE.toAbsolutePath()
                + "; rerun without -Dpin.writeReference to check against it");
    }

    private static Map<String, List<String>> readReference() throws IOException {
        Map<String, List<String>> out = new LinkedHashMap<>();
        List<String> current = null;
        for (String line : resourceLines(REFERENCE)) {
            if (line.startsWith("== ")) {
                current = new ArrayList<>();
                out.put(line.substring(3).trim(), current);
            } else if (current != null && !line.isBlank()) {
                current.add(line);
            }
        }
        return out;
    }

    /** Cases: a line "== <label> <text>", then one braced MC set; '//' lines are comments. */
    private static List<LevBasicShortTest.Case> cases(String resource) throws IOException {
        List<LevBasicShortTest.Case> out = new ArrayList<>();
        String label = null;
        String text = null;
        List<String> block = new ArrayList<>();
        for (String line : resourceLines(resource)) {
            if (line.startsWith("== ")) {
                if (label != null) {
                    out.add(new LevBasicShortTest.Case(label, text, block));
                }
                String[] parts = line.substring(3).split(" ", 2);
                label = parts[0];
                text = parts.length > 1 ? parts[1] : "";
                block = new ArrayList<>();
            } else if (label != null && !line.isBlank() && !(line.startsWith("//") && block.isEmpty())) {
                block.add(line);
            }
        }
        if (label != null) {
            out.add(new LevBasicShortTest.Case(label, text, block));
        }
        return out;
    }

    private static List<String> resourceLines(String resource) throws IOException {
        try (InputStream in = ProverPinTest.class.getResourceAsStream(resource)) {
            if (in == null) {
                throw new IOException("missing test resource " + resource);
            }
            return Arrays.asList(new String(in.readAllBytes(), StandardCharsets.UTF_8).split("\\R"));
        }
    }
}
