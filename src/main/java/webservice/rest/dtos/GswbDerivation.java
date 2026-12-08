package webservice.rest.dtos;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;

/**
 * How one set of meaning constructors was proved, when the request asked for an explanation
 * (explainFail): Lev gives the set's graph analysis, Hepple a natural-deduction proof per
 * reading or, for a set without one, the chart-based explanation of the failure.
 */
public class GswbDerivation {

    /** The set's mcSetId from the request, else "S" + its index. */
    public String mcSetId;
    public String solutionKey;
    /** The readings this set yielded; empty when it has none. */
    public List<String> solutionIds = new ArrayList<>();
    /** Lev: the prover's graph analysis of this set, shared by its readings. */
    public Object graph;
    /** Hepple: each reading's natural-deduction proof, by solution id, in the requested style. */
    public LinkedHashMap<String, String> proofs = new LinkedHashMap<>();
    /** Hepple, a set without a reading: why, from this set's charts. */
    public String explanation;

    public GswbDerivation() {}
}
