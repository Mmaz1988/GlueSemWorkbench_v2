package webservice.rest.dtos;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;

/**
 * How one set of meaning constructors was proved. The readings' proofs ({@link #proofTrees}) are
 * always there; the rest only when the request asked for an explanation (explainFail): Lev's
 * graph analysis, Hepple's proofs as text, and for a set without a reading what could be derived.
 */
public class GswbDerivation {

    /** The set's mcSetId from the request, else "S" + its index. */
    public String mcSetId;
    public String solutionKey;
    /** The readings this set yielded; empty when it has none. */
    public List<String> solutionIds = new ArrayList<>();
    /** Each reading's natural-deduction proof, by solution id. */
    public LinkedHashMap<String, GswbProofNode> proofTrees = new LinkedHashMap<>();
    /** A set without a reading: the largest derivations that could not be combined any further. */
    public List<GswbProofNode> partialProofTrees = new ArrayList<>();
    /** Lev: the prover's graph analysis of this set, shared by its readings. */
    public Object graph;
    /** Hepple: each reading's natural-deduction proof, by solution id, in the requested style. */
    public LinkedHashMap<String, String> proofs = new LinkedHashMap<>();
    /** Hepple, a set without a reading: why, from this set's charts. */
    public String explanation;

    public GswbDerivation() {}
}
