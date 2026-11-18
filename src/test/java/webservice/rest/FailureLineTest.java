package webservice.rest;

import org.junit.jupiter.api.Test;
import utilities.PrintDRT;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assumptions.assumeTrue;

/** A failed deduction tells the user what failed in one line; the detail stays in the log. */
class FailureLineTest {

    @Test
    void aPrologRenderingFailureIsOneLineWithoutPrologsOutput() {
        assumeTrue(swiplAvailable(), "swipl not on PATH");
        Exception error = assertThrows(RuntimeException.class, () -> PrintDRT.printDRT(
                List.of("solution(10,app((\\P.(\\Q.([x],[])+P@x+Q@x)),lam(X,X)))."), true));

        assertEquals("Prolog could not render the DRS (exit 4)", GswbController.oneLine(error));
    }

    @Test
    void anExceptionWithoutAMessageIsNamedByItsType() {
        assertEquals("NullPointerException", GswbController.oneLine(new NullPointerException()));
        assertEquals(200, GswbController.oneLine(new IllegalStateException("x".repeat(500))).length());
    }

    private static boolean swiplAvailable() {
        try {
            return new ProcessBuilder("swipl", "--version").start().waitFor() == 0;
        } catch (Exception e) {
            return false;
        }
    }
}
