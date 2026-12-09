package prover;

import glueSemantics.linearLogic.Sequent;
import glueSemantics.parser.GlueParser;
import glueSemantics.parser.LexicalEntries;
import main.Settings;
import org.junit.jupiter.api.Test;

import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;

/**
 * searchProof hands a prover's error to its caller. It used to print the stack trace and return
 * null, so /deduce failed the set later with an unrelated NullPointerException.
 */
class SearchProofPropagatesErrorsTest {

    @Test
    void aProverErrorReachesTheCaller() throws Exception {
        LexicalEntries entries = new GlueParser(false).parseMeaningConstructorList(
                List.of("{", "bark : (g_e -o f_t)", "rex : g_e", "}"));
        LLProver failing = new LLProver2(new Settings(), new StringBuilder()) {
            @Override
            public void deduce(Sequent seq) throws ProverException {
                throw new ProverException("the prover's own reason");
            }
        };
        ProverException thrown = assertThrows(ProverException.class, () -> failing.searchProof(1, entries, true));
        assertEquals("the prover's own reason", thrown.getMessage());
    }
}
