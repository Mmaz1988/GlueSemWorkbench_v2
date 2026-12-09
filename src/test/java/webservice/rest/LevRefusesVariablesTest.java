package webservice.rest;

import main.Settings;
import org.junit.jupiter.api.Test;
import utilities.LexVariableHandler;
import webservice.rest.dtos.GswbDerivation;
import webservice.rest.dtos.GswbOutput;
import webservice.rest.dtos.GswbPreferences;
import webservice.rest.dtos.GswbRequest;

import static org.junit.jupiter.api.Assertions.*;

/**
 * The Lev prover has no glue variables (only Hepple has linear quantification): a set with a
 * quantified or variable glue term is refused before proving, and /deduce says so -- as the
 * deduction's failure when nothing was derived, and as that set's explanation. It used to find
 * no reading without a word (clean-up D1).
 */
class LevRefusesVariablesTest {

    private static final String QUANTIFIED = String.join("\n", "{",
            "dog : (v_e -o r_t)",
            "every : ((v_e -o r_t) -o AX_t.((g_e -o X_t) -o X_t))",
            "bark : (g_e -o f_t)", "}");
    private static final String PLAIN = String.join("\n", "{", "bark : (g_e -o f_t)", "rex : g_e", "}");

    private static GswbOutput deduce(String premises, int prover, boolean explain) throws Exception {
        LexVariableHandler.resetVars();
        GswbPreferences prefs = new GswbPreferences(prover, 0, explain, false, true, false, false, Settings.NDFULL);
        return new GswbController().glueDeduce(new GswbRequest(premises, prefs));
    }

    @Test
    void levRefusesAQuantifiedSetAndSaysWhy() throws Exception {
        GswbOutput output = deduce(QUANTIFIED, Settings.LEV, false);
        assertTrue(output.solutions.isEmpty());
        assertNotNull(output.failure);
        assertTrue(output.failure.contains("Lev prover") && output.failure.contains("Hepple"), output.failure);
    }

    @Test
    void theRefusedSetsExplanationSaysWhy() throws Exception {
        GswbOutput output = deduce(QUANTIFIED, Settings.LEV, true);
        assertEquals(1, output.derivations.size());
        GswbDerivation refused = output.derivations.get(0);
        assertTrue(refused.solutionIds.isEmpty());
        assertNull(refused.graph);
        assertTrue(refused.explanation.contains("Lev prover"), refused.explanation);
    }

    @Test
    void anotherSetsReadingsStayAndAreNoFailure() throws Exception {
        GswbOutput output = deduce(QUANTIFIED + "\n" + PLAIN, Settings.LEV, true);
        assertEquals(1, output.solutions.size());
        assertNull(output.failure);
        assertTrue(output.derivations.stream().anyMatch(d -> d.explanation != null && d.explanation.contains("Lev prover")));
    }

    @Test
    void heppleProvesTheQuantifiedSet() throws Exception {
        GswbOutput output = deduce(QUANTIFIED, Settings.HEPPLE, false);
        assertEquals(1, output.solutions.size());
        assertNull(output.failure);
    }
}
