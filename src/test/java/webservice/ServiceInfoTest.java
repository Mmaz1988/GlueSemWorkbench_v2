package webservice;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.io.File;
import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;

import static org.junit.jupiter.api.Assertions.*;

class ServiceInfoTest {

    @Test
    void findsAProgramOnlyWhereItCanRun(@TempDir Path dir) throws IOException {
        Path program = Files.writeString(dir.resolve("tool"), "x");
        String path = dir.resolve("none") + File.pathSeparator + File.pathSeparator + dir;
        assertFalse(ServiceInfo.onPath("tool", path));
        assertTrue(program.toFile().setExecutable(true));
        assertTrue(ServiceInfo.onPath("tool", path));
        assertFalse(ServiceInfo.onPath("tool", null));
    }

    @Test
    void classesOutsideAJarAreADevelopmentVersion() {
        assertEquals("development", ServiceInfo.version());
    }
}
