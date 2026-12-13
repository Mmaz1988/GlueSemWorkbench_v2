package webservice.rest.dtos;

import java.util.ArrayList;
import java.util.List;

/**
 * A step of a natural-deduction proof: what it concludes, by which rule, from which premises.
 * Both meanings are sent, so a view can change the proof's style without another deduction.
 */
public class GswbProofNode {

    /** "E" (the first premise applied to the second), "I" (a hypothesis discharged), or null: a leaf. */
    public String rule;
    /** A leaf: its number, if it is a hypothesis; an "I" step: the number of the one it discharges. */
    public Integer hypothesis;
    public String glue;
    public String meaning;
    /** The meaning without its lambdas, cut off where it is long. */
    public String shortMeaning;
    /** A leaf: the SYN-ID of its meaning constructor, if it has one. A hypothesis has that of the
     *  constructor it was compiled out of. */
    public Integer sourceIndex;
    public List<GswbProofNode> premises = new ArrayList<>();

    public GswbProofNode() {}
}
