package prover.categoryGraph;

import glueSemantics.linearLogic.Category;
import glueSemantics.linearLogic.Premise;
import prover.LLProver;
import prover.ProverException;
import prover.SolutionObject;
import prover.VariableBindingException;

import java.util.*;
import java.util.stream.Collectors;

public class History {

    public LLProver prover;
    public Category category;
    public LinkedHashSet<Integer> indexSet;
    public Integer mainIndex;
    public Integer lastModifierMainIndex;
    public Set<Integer> requirements = new HashSet<>();
    public Set<Integer> discharges = new HashSet<>();
    //0 func //1 argument
    public Set<HashMap<Integer,History>> parents;
    public Premise p;
    public QuantForce quantifierForce;
    public enum QuantForce {
        UNIVERSAL,
        EXISTENTIAL,
        OTHER
    }

    public HashSet<String> scopeDiscriminants = new HashSet<>();
    /** Which scoping modifier outscopes which in this derivation, as (outer, inner) premise ids:
     *  a modifier applied over a history outscopes every scoping modifier already in it. */
    public LinkedHashSet<List<Integer>> scopePairs = new LinkedHashSet<>();
    public Set<Integer> insituIndices = new HashSet<>();
    public Map<Integer, LinkedHashSet<Integer>> scopeSourceIndices = new HashMap<>();

    public String stage;

    public List<SolutionObject> results;
    public History(Category category, LinkedHashSet<Integer> indexSet, Set<HashMap<Integer,History>> parents, Premise p, LLProver prover)
    {
        this.prover = prover;
        this.category = category;
        this.indexSet = indexSet;
        this.parents = parents;
        this.p = p;
        if (p != null && p.stage != null) {
            this.stage = p.stage;
        }
        if (p != null && p.isInsitu()) {
            this.insituIndices.addAll(indexSet);
        }
        calculateMainIndex();

        /*

        if (p.getSemTerm() instanceof SemanticExpression)
        {
            if (p.getSemTerm() instanceof SemQuantEx) {
                if (((SemQuantEx) p.getSemTerm()).getQuantifier() == SemQuantEx.SemQuant.UNI) {
                    this.quantifierForce = QuantForce.UNIVERSAL;
                } else if (((SemQuantEx) p.getSemTerm()).getQuantifier() == SemQuantEx.SemQuant.EX) {
                    this.quantifierForce = QuantForce.EXISTENTIAL;
                }
            }
            else{
                this.quantifierForce = QuantForce.OTHER;
                }
            }

*/

    }

    public History(Category category, LinkedHashSet<Integer> indexSet, Set<HashMap<Integer,History>> parents, LLProver prover)
    {
        this.prover = prover;
        this.category = category;
        this.indexSet = indexSet;
        this.parents = parents;
        calculateMainIndex();

        this.quantifierForce = this.parents.stream().findAny().get().get(0).quantifierForce;
    }

    @Override
    public String toString() {


        return category.toString() + " " + indexSet + " (" + parents + ")";
    }

    /** The meanings this history derives, each combination logged; kept once found. */
    public List<SolutionObject> calculateSolutions(StringBuilder resultBuilder) throws VariableBindingException, ProverException {
        return calculateSolutions(resultBuilder, true);
    }

    /**
     * The meanings this history derives, each combination logged to {@code resultBuilder} when
     * one is given. The proof keeps them ({@code memoise}); the graph's labels are computed afresh,
     * because LFGxDRT stores a referent's display name on the referent itself and every new term
     * renumbers the referents it shares: a kept term printed later shows stale, colliding names.
     */
    private List<SolutionObject> calculateSolutions(StringBuilder resultBuilder, boolean memoise) throws VariableBindingException, ProverException {

        if (memoise && results != null)
        {
            return results;
        }

        List<SolutionObject> results = new ArrayList<>();

        for (HashMap<Integer,History> parentLinks : parents)
        {
            Set<Premise> func = new LinkedHashSet<>();
            Set<Premise> arg = new LinkedHashSet<>();


            if (parentLinks.get(0).p != null)
            {
                func.add(parentLinks.get(0).p);
            } else
            {
                func.addAll(parentLinks.get(0).calculateSolutions(resultBuilder, memoise).stream().map(x -> x.solution).collect(Collectors.toList()));
            }

            if (parentLinks.get(1).p != null)
            {
                arg.add(parentLinks.get(1).p);
            } else
            {
                arg.addAll(parentLinks.get(1).calculateSolutions(resultBuilder, memoise).stream().map(x -> x.solution).collect(Collectors.toList()));
            }

            for (Premise p : func)
            {


                for (Premise q : arg)
                {

                    try {
                        p = prover.ensureLfgxDrtSemantic(p);
                        q = prover.ensureLfgxDrtSemantic(q);
                    } catch (Exception e) {
                        throw new RuntimeException("Failed to prepare LFGxDRT semantics", e);
                    }

                    prover.db.attemptedCombination++;
                    Premise r = prover.combinePremises(p,q);
                    SolutionObject so = new SolutionObject(r);
                    if (r != null ) {
                        if (r.getPremiseIDs().equals(this.indexSet)) {
                            if (resultBuilder != null) {
                                resultBuilder.append("Combining function " + p.toString() + " with argument " + q.toString() + " to get " + r.toString() + "\n");
                            }
                            prover.db.combinations++;
                            results.add(so);
                        }
                    }
                }
            }

        }


        if (memoise && !results.isEmpty())
        {
            this.results = results;
        }

        return results;



    }

    /** The meanings this history derives, computed afresh and not logged (the graph's labels). */
    public List<SolutionObject> calculateSolutions() throws VariableBindingException, ProverException {
        return calculateSolutions(null, false);
    }


    public void calculateMainIndex()
    {
        if (indexSet.size() == 1)
        {
            this.mainIndex = indexSet.stream().findAny().get();
        } else
        {
            this.mainIndex = parents.stream().findAny().get().get(0).mainIndex;
        }

    }

    public static List<History> categorySort(List<History> histories){
        List<History> output = new ArrayList<>();
        HashMap<Integer,List<History>> sortByDepth = new HashMap<>();

        for (History h : histories)
        {
            Integer depthCounter = 0;
            Category current = h.category;

            while(current.left != null)
            {
                depthCounter++;
                current = current.right;
            }

            sortByDepth.computeIfAbsent(depthCounter, k -> new ArrayList<>());
            sortByDepth.get(depthCounter).add(h);
        }

        //sort keys of sortByDepth inascending order
        List<Integer> sortedKeys = new ArrayList<>(sortByDepth.keySet());
        Collections.sort(sortedKeys);

        for (Integer i : sortedKeys)
        {
            //sort histories in sortByDepth.get(i) by mainIndex
            output.addAll(sortByDepth.get(i).stream().sorted(Comparator.comparingInt(o -> o.mainIndex)).collect(Collectors.toList()));
        }

        return output;

    }


    public String printParentGraph() {

return null;
    }

}
