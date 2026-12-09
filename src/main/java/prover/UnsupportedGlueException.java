package prover;

/**
 * A prover was given glue it does not handle: the Lev prover has no variables, so a set with a
 * quantified (AX_t.) or variable (X_t) glue term is refused before proving rather than left to
 * find no reading. Not a crash: the set has no readings, and the message says why.
 */
public class UnsupportedGlueException extends ProverException {

    public UnsupportedGlueException(String message) {
        super(message);
    }
}
