package prover;

import glueSemantics.linearLogic.Premise;
import glueSemantics.parser.GlueParser;
import main.NaturalDeductionProof;
import main.Settings;
import org.junit.jupiter.api.Test;
import utilities.LexVariableHandler;
import webservice.rest.dtos.GswbProofNode;

import java.util.ArrayList;
import java.util.Collection;
import java.util.HashSet;
import java.util.List;
import java.util.Set;
import java.util.stream.Collectors;

import static org.junit.jupiter.api.Assertions.*;

/**
 * Natural-deduction proofs of both provers. Lev and Hepple derive a reading by the same steps, so
 * each of Lev's proofs must be one of Hepple's; Hepple can have more, as Lev leaves out scope
 * variants.
 */
class ProofTreeTest {

    private static final String BASIC_SHORT = "/lev/basic-short-inference.txt";

    private static LLProver prove(int prover, int outputStyle, List<String> lines, List<SolutionObject> solutions) throws Exception {
        LexVariableHandler.resetVars();
        Settings settings = new Settings();
        settings.setProverType(prover);
        settings.setAllowRelaxedGraph(true);
        settings.setSemanticOutputStyle(outputStyle);
        settings.setExplainFail(true);
        LLProver llProver = LLProver.forSettings(settings, new StringBuilder());
        solutions.addAll(llProver.searchProof(1, new GlueParser(false).parseMeaningConstructorList(lines), true));
        return llProver;
    }

    /** The proof's steps and glue; meanings name variables by the order the prover made them in. */
    private static String steps(GswbProofNode node) {
        String rule = node.rule == null ? (node.hypothesis == null ? "" : "hyp") : node.rule;
        return rule + "[" + node.glue + node.premises.stream().map(ProofTreeTest::steps).collect(Collectors.joining()) + "]";
    }

    private static Set<String> proofs(int prover, List<String> lines) throws Exception {
        List<SolutionObject> solutions = new ArrayList<>();
        prove(prover, Settings.PLAIN, lines, solutions);
        return solutions.stream().map(so -> steps(NaturalDeductionProof.getProofTree(so.solution))).collect(Collectors.toSet());
    }

    @Test
    void eachOfLevsProofsIsOneOfHepples() throws Exception {
        int readings = 0;
        for (LevBasicShortTest.Case c : ProverPinTest.cases(BASIC_SHORT)) {
            Set<String> lev = proofs(Settings.LEV, c.lines());
            readings += lev.size();
            Set<String> hepple = proofs(Settings.HEPPLE, c.lines());
            assertTrue(hepple.containsAll(lev), c.label());
        }
        assertTrue(readings >= 50, "only " + readings + " proofs compared");
    }

    /** Printing a proof reads the meanings of all its steps, which share LFGxDRT referents. */
    @Test
    void readingAProofLeavesTheReadingAsItWas() throws Exception {
        for (LevBasicShortTest.Case c : ProverPinTest.cases(BASIC_SHORT)) {
            List<SolutionObject> solutions = new ArrayList<>();
            prove(Settings.LEV, Settings.LFGXDRT, c.lines(), solutions);
            for (SolutionObject so : solutions) {
                String before = so.solution.getSemTerm().toString();
                GswbProofNode root = NaturalDeductionProof.getProofTree(so.solution);
                assertEquals(before, root.meaning, c.label());
                assertEquals(before, so.solution.getSemTerm().toString(), c.label());
                assertEveryHypothesisIsDischarged(root, new HashSet<>(), c.label());
            }
        }
    }

    private static void assertEveryHypothesisIsDischarged(GswbProofNode node, Set<Integer> open, String label) {
        if (node.rule == null && node.hypothesis != null) {
            assertTrue(open.contains(node.hypothesis), label + ": hypothesis " + node.hypothesis);
        }
        Set<Integer> inside = new HashSet<>(open);
        if ("I".equals(node.rule)) {
            inside.add(node.hypothesis);
        }
        node.premises.forEach(premise -> assertEveryHypothesisIsDischarged(premise, inside, label));
    }

    /** Without one of its constructors a set has no reading; what is left is accounted for whole. */
    @Test
    void aSetWithoutAReadingGivesPartialProofsOfAllItsPremises() throws Exception {
        for (int prover : new int[]{Settings.LEV, Settings.HEPPLE}) {
            int unprovable = 0;
            for (LevBasicShortTest.Case c : ProverPinTest.cases(BASIC_SHORT).subList(0, 12)) {
                for (int drop = 0; drop < c.lines().size(); drop++) {
                    if (!c.lines().get(drop).contains(" : ")) {
                        continue;
                    }
                    List<String> lines = new ArrayList<>(c.lines());
                    lines.remove(drop);
                    List<SolutionObject> solutions = new ArrayList<>();
                    LLProver llProver = prove(prover, Settings.PLAIN, lines, solutions);
                    if (!solutions.isEmpty()) {
                        continue;
                    }
                    unprovable++;
                    List<Premise> uncombined = llProver.uncombinedPremises();
                    String label = prover + " " + c.label() + " without " + c.lines().get(drop);
                    List<Integer> used = new ArrayList<>();
                    uncombined.stream().map(NaturalDeductionProof::getProofTree).forEach(tree -> constructors(tree, used));
                    long premises = lines.stream().filter(line -> line.contains(" : ")).count();
                    assertEquals(premises, used.size(), label);
                    assertEquals(premises, new HashSet<>(used).size(), label);
                    if (premises > 3) {
                        assertTrue(uncombined.size() < premises, label + ": nothing was combined");
                    }
                }
            }
            assertTrue(unprovable > 50, "only " + unprovable + " unprovable sets");
        }
    }

    private static void constructors(GswbProofNode node, Collection<Integer> out) {
        if (node.rule == null && node.hypothesis == null) {
            out.add(node.sourceIndex);
        }
        node.premises.forEach(premise -> constructors(premise, out));
    }
}
