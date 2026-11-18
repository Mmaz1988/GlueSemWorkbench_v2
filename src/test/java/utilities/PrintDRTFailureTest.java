package utilities;

import org.junit.jupiter.api.Test;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assumptions.assumeTrue;

/**
 * A solution Prolog cannot read fails the rendering, quickly and with Prolog's own error. It
 * used to open Prolog's interactive debugger, wait out the 5 s timeout, and hand back nothing,
 * so the unrendered solution term stood in for the DRS (LFGxDRT notation sent to a Prolog-DRT
 * run, 2026-11-17: Vampire found no DRS in any reading).
 */
class PrintDRTFailureTest {

    @Test
    void anUnreadableSolutionFailsWithPrologsErrorAndDoesNotWaitForTheTimeout() {
        assumeTrue(swiplAvailable(), "swipl not on PATH");
        long started = System.currentTimeMillis();

        Exception error = assertThrows(RuntimeException.class, () -> PrintDRT.printDRT(
                List.of("solution(10,app((\\P.(\\Q.([x],[])+P@x+Q@x)),lam(X,X)))."), true));

        long ms = System.currentTimeMillis() - started;
        assertTrue(ms < 4000, "took " + ms + " ms: it waited for the timeout");
        assertTrue(error.getMessage().contains("Syntax error"), error.getMessage());
    }

    @Test
    void aReadableSolutionStillRenders() {
        assumeTrue(swiplAvailable(), "swipl not on PATH");
        String out = String.join("", PrintDRT.printDRT(List.of("solution(1,drs([X],[pred(dog,X)]))."), true));
        assertTrue(out.contains("dog(x1)"), out);
    }

    private static boolean swiplAvailable() {
        try {
            return new ProcessBuilder("swipl", "--version").start().waitFor() == 0;
        } catch (Exception e) {
            return false;
        }
    }
}
