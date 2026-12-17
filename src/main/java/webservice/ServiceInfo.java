package webservice;

import java.io.File;
import java.io.IOException;
import java.io.InputStream;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.Properties;

/** What /health says about this build and machine (xleplusglue docs/plans/INSTALLER_PLAN.md, Stage 3). */
public final class ServiceInfo {

    private static final String VERSION = version(ServiceInfo.class.getProtectionDomain().getCodeSource() == null ? ""
            : ServiceInfo.class.getProtectionDomain().getCodeSource().getLocation().toString());

    private ServiceInfo() {
    }

    /** The commit the jar was built from; "development" when run from classes (IntelliJ, tests),
     *  where the last Maven build's gswb-git.properties would name an old one. */
    public static String version() {
        return VERSION;
    }

    private static String version(String codeSource) {
        if (!codeSource.contains(".jar")) {
            return "development";
        }
        Properties git = new Properties();
        try (InputStream in = ServiceInfo.class.getResourceAsStream("/gswb-git.properties")) {
            if (in == null) {
                return "unknown";
            }
            git.load(in);
        } catch (IOException e) {
            return "unknown";
        }
        String commit = git.getProperty("git.commit.id.abbrev", "unknown");
        String time = git.getProperty("git.commit.time", "");
        return commit + ("true".equals(git.getProperty("git.dirty")) ? " with uncommitted changes" : "")
                + (time.length() >= 10 ? ", " + time.substring(0, 10) : "");
    }

    /** Whether {@code program} is on the PATH, where the calls to it look. Not started. */
    public static boolean onPath(String program) {
        return onPath(program, System.getenv("PATH"));
    }

    static boolean onPath(String program, String searchPath) {
        if (searchPath == null) {
            return false;
        }
        for (String folder : searchPath.split(File.pathSeparator)) {
            for (String name : new String[]{program, program + ".exe"}) {
                Path file = folder.isBlank() ? null : Paths.get(folder, name);
                if (file != null && Files.isRegularFile(file) && Files.isExecutable(file)) {
                    return true;
                }
            }
        }
        return false;
    }
}
