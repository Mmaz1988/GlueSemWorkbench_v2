package webservice.rest;

import main.Settings;
import org.junit.jupiter.api.Test;
import utilities.LexVariableHandler;
import webservice.rest.dtos.GswbDerivation;
import webservice.rest.dtos.GswbOutput;
import webservice.rest.dtos.GswbPreferences;
import webservice.rest.dtos.GswbRequest;

import java.util.List;

import static org.junit.jupiter.api.Assertions.*;

/**
 * With explainFail, /deduce explains every set of meaning constructors on its own: Hepple with a
 * natural-deduction proof per reading (in the requested style) or, for a set without a reading,
 * the explanation from that set's charts; Lev with that set's graph. The controller refactor of
 * 2026-03-01 had dropped Hepple's explanation, and before it the charts and the graph were read
 * after all sets were proved, so they described the last set only.
 */
class DerivationsTest {

    /** Set 0 cannot be proved (its argument is of another resource), set 1 proves dog(rex):
     *  read after the loop, set 0's explanation would come from set 1's charts. */
    private static final String PREMISES = String.join("\n",
            "{", "cat : (h_e -o h_t)", "tom : k_e", "}",
            "{", "dog : (g_e -o g_t)", "rex : g_e", "}");

    private static GswbDerivation proved(GswbOutput output) {
        return output.derivations.stream().filter(d -> !d.solutionIds.isEmpty()).findFirst().orElseThrow();
    }

    private static GswbDerivation failed(GswbOutput output) {
        return output.derivations.stream().filter(d -> d.solutionIds.isEmpty()).findFirst().orElseThrow();
    }

    private static GswbOutput deduce(int prover, boolean explain, int style) throws Exception {
        LexVariableHandler.resetVars();
        GswbPreferences prefs = new GswbPreferences(prover, 0, explain, false, true, false, false, style);
        return new GswbController().glueDeduce(new GswbRequest(PREMISES, prefs));
    }

    @Test
    void heppleGivesAProofPerReadingAndExplainsTheSetWithout() throws Exception {
        GswbOutput output = deduce(Settings.HEPPLE, true, Settings.NDFULL);

        assertEquals(1, output.solutions.size());
        assertEquals(2, output.derivations.size());
        GswbDerivation proved = proved(output);
        GswbDerivation failed = failed(output);

        assertEquals(List.of(output.solutions.get(0).id), proved.solutionIds);
        String proof = proved.proofs.get(output.solutions.get(0).id);
        assertNotNull(proof);
        assertTrue(proof.contains("dog"), proof);
        assertNull(proved.explanation);

        assertTrue(failed.solutionIds.isEmpty());
        assertTrue(failed.proofs.isEmpty());
        assertNotNull(failed.explanation);
        // This set's charts, not the first's.
        assertTrue(failed.explanation.contains("h_e") || failed.explanation.contains("k_e"), failed.explanation);
        assertFalse(failed.explanation.contains("g_e"), failed.explanation);
    }

    @Test
    void theStyleIsTheRequestedOne() throws Exception {
        String full = proved(deduce(Settings.HEPPLE, true, Settings.NDFULL)).proofs.values().iterator().next();
        String none = proved(deduce(Settings.HEPPLE, true, Settings.NOSEM)).proofs.values().iterator().next();
        assertNotEquals(full, none);
        assertTrue(full.contains("dog"), full);
        assertFalse(none.contains("dog"), none);
    }

    @Test
    void levGivesEachSetItsOwnGraph() throws Exception {
        GswbOutput output = deduce(Settings.LEV, true, Settings.NDFULL);

        assertEquals(2, output.derivations.size());
        output.derivations.forEach(derivation -> {
            assertNotNull(derivation.graph);
            assertTrue(derivation.proofs.isEmpty());
        });
        // Each graph is its own set's: the failing set's mentions only its own resources.
        String failedGraph = new com.fasterxml.jackson.databind.ObjectMapper().writeValueAsString(failed(output).graph);
        String provedGraph = new com.fasterxml.jackson.databind.ObjectMapper().writeValueAsString(proved(output).graph);
        assertTrue(failedGraph.contains("h_") || failedGraph.contains("k_"), failedGraph);
        assertFalse(failedGraph.contains("g_"), failedGraph);
        assertTrue(provedGraph.contains("g_"), provedGraph);
        assertEquals(List.of(output.solutions.get(0).id), proved(output).solutionIds);
    }

    @Test
    void noExplanationNoDerivations() throws Exception {
        assertNull(deduce(Settings.HEPPLE, false, Settings.NDFULL).derivations);
        assertNull(deduce(Settings.LEV, false, Settings.NDFULL).derivations);
    }
}
