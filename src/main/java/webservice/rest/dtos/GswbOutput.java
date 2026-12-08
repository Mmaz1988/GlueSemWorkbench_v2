package webservice.rest.dtos;

import java.util.List;
import java.util.LinkedHashMap;

/**
 * Semantic deduction response: the solutions, each with its semanticAnalysis (the analysis
 * model), and the synSemMapping over all of them.
 */
public class GswbOutput {
    public List<GswbSolution> solutions;
    public LinkedHashMap<String, List<String>> synSemMapping;
    public String log;
    /** One per set of meaning constructors, in the order of the solutions; only for /deduce
     *  with explainFail. */
    public List<GswbDerivation> derivations;
    public List<GswbDiscriminant> discriminants;
    /** Milliseconds this deduction took (/deduce, or one /gswb_batch_proof item). */
    public Long elapsedMs;
    /** Set when the deduction failed: one line saying what failed, for the user. The details
     *  are in GSWB's log. A failed deduction has no solutions. */
    public String failure;

    public GswbOutput() {}

    public GswbOutput(List<GswbSolution> solutions, String log, List<GswbDerivation> derivations, List<GswbDiscriminant> discriminants)
    {
        this.solutions = solutions;
        this.synSemMapping = new LinkedHashMap<>();
        solutions.forEach(solution -> solution.synSemMapping.forEach((syntaxId, semanticIds) ->
                this.synSemMapping.computeIfAbsent(syntaxId, ignored -> new java.util.ArrayList<>())
                        .addAll(semanticIds)));
        this.synSemMapping.replaceAll((syntaxId, semanticIds) -> semanticIds.stream().distinct().toList());
        this.log = log;
        this.derivations = derivations;
        this.discriminants = discriminants;
    }
}
