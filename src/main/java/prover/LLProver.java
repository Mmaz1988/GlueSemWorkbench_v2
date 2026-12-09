package prover;

import glueSemantics.linearLogic.LLFormula;
import glueSemantics.linearLogic.Premise;
import glueSemantics.linearLogic.Sequent;
import glueSemantics.parser.LexicalEntries;
import glueSemantics.semantics.MeaningConstructor;
import glueSemantics.semantics.LfgxDrtSemanticRepresentation;
import main.InputOutputProcessor;
import main.Settings;
import main.WorkbenchMain;
import glueSemantics.semantics.SemanticRepresentation;
import glueSemantics.semantics.lambda.FuncApp;
import glueSemantics.semantics.lambda.SemAtom;
import glueSemantics.semantics.lambda.SemFunction;
import glueSemantics.semantics.lambda.SemSet;
import glueSemantics.semantics.lambda.SemType;
import utilities.Debugging;

import java.util.*;
import java.util.logging.Logger;

public abstract class LLProver {
    public Debugging db;
    private Settings settings;
    private LinkedList<SolutionObject> solutions = new LinkedList<>();

    private LexicalEntries lexicalEntries;

    public HashSet<String> discriminants = new HashSet<>();
    public LinkedHashMap<String, LinkedHashSet<String>> scope2instantiations = new LinkedHashMap<>();
    public LinkedHashMap<String, LinkedHashMap<String, LinkedHashSet<String>>> scope2InstantiationsByOrigin = new LinkedHashMap<>();
    public LinkedHashMap<String, List<LinkedHashSet<Integer>>> scope2SourceIndexGroups = new LinkedHashMap<>();
    public LinkedHashMap<String, LinkedHashMap<String, List<LinkedHashSet<Integer>>>> scope2SourceIndexGroupsByOrigin = new LinkedHashMap<>();
    public String currentProofOrigin;

    private final static Logger LOGGER = Logger.getLogger(WorkbenchMain.class.getName());

    /**
     * The prover the settings name: {@link Settings#HEPPLE} (LLProver2) or {@link Settings#LEV}
     * (LLProver1, which also proves staged input). Any other index is refused: the CLI used to
     * run Hepple for it without a word, the web service built no prover at all.
     */
    public static LLProver forSettings(Settings settings, StringBuilder log) {
        int type = settings.getProverType();
        if (type == Settings.HEPPLE) {
            return new LLProver2(settings, log);
        }
        if (type == Settings.LEV) {
            return new LLProver1(settings, log);
        }
        throw new IllegalArgumentException("Unknown prover type " + type + " (0: HEPPLE, 1: LEV)");
    }

    public LLProver(){}

    public abstract void  deduce(Sequent seq) throws ProverException, VariableBindingException;

    public abstract Premise combinePremises(Premise functor, Premise argument) throws VariableBindingException, ProverException;
    public LinkedList<SolutionObject> getSolutions() {
        return solutions;
    }

    public void setSolutions(LinkedList<SolutionObject> solutions) {
        this.solutions = solutions;
    }

    public Settings getSettings() {
        return this.settings;
    }

    public void setSettings(Settings settings) {
        this.settings = settings;
    }

    public static Logger getLOGGER() {
        return LOGGER;
    }

    public abstract StringBuilder getProofBuilder();

    public abstract void setProofBuilder(StringBuilder proofBuilder);

    public Premise ensureLfgxDrtSemantic(Premise premise) throws Exception {
        if (premise == null || getSettings() == null || getSettings().getSemanticOutputStyle() != Settings.LFGXDRT) {
            return premise;
        }
        if (premise.getSemTerm() instanceof LfgxDrtSemanticRepresentation) {
            return premise;
        }

        LfgxDrtSemanticRepresentation converted = LfgxDrtSemanticRepresentation.fromGswb((glueSemantics.semantics.lambda.SemanticExpression) premise.getSemTerm(), premise.getSourceIndex());
        Premise normalized = new Premise(premise.getPremiseIDs(), converted, premise.getGlueTerm().clone());
        normalized.setSourceIndex(premise.getSourceIndex());
        normalized.setInsitu(premise.isInsitu());
        normalized.setNonScoping(premise.isNonScoping());
        normalized.stage = premise.stage;
        return normalized;
    }

    protected de.ukon.lfgxdrt.SemanticExpression asLfgExpression(glueSemantics.semantics.SemanticRepresentation semanticRepresentation) throws Exception {
        if (semanticRepresentation instanceof LfgxDrtSemanticRepresentation wrapped) {
            return wrapped.getDelegate();
        }
        Integer sourceIndex = semanticRepresentation.getSourceIndex();
        return LfgxDrtSemanticRepresentation.fromGswb((glueSemantics.semantics.lambda.SemanticExpression) semanticRepresentation, sourceIndex).getDelegate();
    }

    protected de.ukon.lfgxdrt.SemanticExpression asLfgAbstractionBody(glueSemantics.semantics.SemanticRepresentation semanticRepresentation) throws Exception {
        if (semanticRepresentation instanceof LfgxDrtSemanticRepresentation wrapped) {
            return wrapped.getDelegate();
        }
        return LfgxDrtSemanticRepresentation.fromGswb((glueSemantics.semantics.lambda.SemanticExpression) semanticRepresentation, semanticRepresentation.getSourceIndex()).getDelegate();
    }

    protected de.ukon.lfgxdrt.lambda_elements.LambdaVariable toLfgVariable(SemAtom atom) {
        de.ukon.lfgxdrt.lambda_elements.LambdaVariable variable = new de.ukon.lfgxdrt.lambda_elements.LambdaVariable(atom.getName(), toLfgType(atom.getType()));
        variable.setSourceIndex(atom.getSourceIndex());
        return variable;
    }

    protected de.ukon.lfgxdrt.lambda_elements.SemType toLfgType(SemType type) {
        if (type == null) {
            return null;
        }
        if (type.getLeft() == null) {
            return new de.ukon.lfgxdrt.lambda_elements.SemType(type.toString());
        }
        return new de.ukon.lfgxdrt.lambda_elements.SemType(toLfgType(type.getLeft()), toLfgType(type.getRight()));
    }

    protected glueSemantics.semantics.SemanticRepresentation wrapLfgAbstractionBody(glueSemantics.semantics.SemanticRepresentation temp, SemAtom binder) throws ProverException {
        try {
            de.ukon.lfgxdrt.SemanticExpression lfgTemp = asLfgAbstractionBody(temp);
            de.ukon.lfgxdrt.lambda_elements.LambdaFunction abstraction = new de.ukon.lfgxdrt.lambda_elements.LambdaFunction(toLfgVariable(binder), lfgTemp);
            return new LfgxDrtSemanticRepresentation(abstraction);
        } catch (Exception e) {
            throw new ProverException("Failed to build LFGx abstraction: " + e.getMessage());
        }
    }

    /**
     * Discharges a hypothesis: abstracts its variable over the meaning derived from it, in the
     * meaning language of the output style. LFGxDRT builds an LFGxDRT lambda; the other styles
     * work on GSWB's own terms. A set of alternatives gets one lambda per alternative, so after
     * application the alternatives are whole readings (not a set inside a formula).
     */
    protected SemanticRepresentation dischargeHypothesis(SemanticRepresentation body, SemAtom binder) throws ProverException {
        if (getSettings().getSemanticOutputStyle() == Settings.LFGXDRT) {
            return wrapLfgAbstractionBody(body, binder);
        }
        if (body instanceof SemSet set) {
            List<SemanticRepresentation> alternatives = new ArrayList<>();
            for (SemanticRepresentation member : set.getMembers()) {
                alternatives.add(new SemFunction(binder, member));
            }
            return new SemSet(alternatives, alternatives.get(0).getType());
        }
        return new SemFunction(binder, body);
    }


    public List<SolutionObject> searchProof(Integer key, LexicalEntries lexicalEntries) throws VariableBindingException, ProverException {
        return searchProof(key, lexicalEntries, false);
    }

    public List<SolutionObject> searchProof(Integer key, LexicalEntries lexicalEntries, Boolean mute) throws VariableBindingException, ProverException {

        this.lexicalEntries = lexicalEntries;
        try {
        if (!mute)
        {
            LOGGER.fine(String.format("Found %d lexical entries for proof with id S%d",lexicalEntries.lexicalEntries.get(key).size(),key));
        }

            Sequent testseq = new Sequent(lexicalEntries.lexicalEntries.get(key));

            deduce(testseq);
            List<SolutionObject> result = new ArrayList<>(getSolutions());


            // LOGGER.info("Found the following deduction(s):\n");
            StringBuilder resultBuilder = new StringBuilder();

        if (!mute) {
            // Whole proof text, once per proof: only the web path reaches this
            // (the CLI builds and prints its own output in WorkbenchMain), so
            // it is debug detail here, not a result.
            LOGGER.fine(this.getProofBuilder().toString());
        }

            StringBuilder solutionBuilder = new StringBuilder();
            solutionBuilder.append(String.format("Found the following solutions for proof with id S%d:\n",key));

                for (SolutionObject so : result) {
                    Premise p = so.solution;
                    solutionBuilder.append(InputOutputProcessor.restoreBackLinearLogicSide(p.toString()));

            }

                /*
                if(this.settings.isExplainFail() && this instanceof LLProver2)
                {
                    settings.setExplanation(failExplainer.explain( ((LLProver2) this).getNonAtomicChart(), ((LLProver2) this).getAtomicChart(),true));
                solutionBuilder.append("None!");
            }
                 */
            if (!mute) {
                LOGGER.fine(solutionBuilder.toString());
            }

            //  LOGGER.info(String.format("Found %d solution(s) for derivation with id S%d",solutions.size(),key) );

            /*
            if (settings.isPartial()) {
                for (Premise part : prover.getDatabase())
                {
                    if (part.getPremiseIDs().size() > 1)
                    {
                        partial.add(part.toString());
                    }
                }

                for (Premise part : prover.getModifiers())
                {
                    if (part.getPremiseIDs().size() > 1)
                    {
                        partial.add(part.toString());
                    }
                }
            }

            */


            if (settings.isDebugging() && !mute) {
                LOGGER.info(String.format("Generated debugging report for proof with id S%d:\n" + db.toString(),key));
                LOGGER.info(String.format("Finished glue derivation of proof with id S%d.",key));
            }

            if (settings.getProverType() == 1 && settings.isVisualize())
            {
                //visualization.getContentPane().add(((LLProver1) prover).analysis.displayGraph());
                ((LLProver1) this).analysis.displayGraph();
                //    visualization.setVisible(true);
            }

            return result;


        } catch (UnsupportedGlueException e) {
            // Not a prover fault: the caller reports why this set has no readings.
            throw e;
        } catch (ProverException e) {
            e.printStackTrace();
        }
    return null;
    }

    public LexicalEntries getLexicalEntries() {
        return lexicalEntries;
    }

    public void setLexicalEntries(LexicalEntries lexicalEntries) {
        this.lexicalEntries = lexicalEntries;
    }

    /** Applies the functor's meaning to the argument's (beta-reduced if the settings say so). */
    public SemanticRepresentation combine(Premise func, Premise argument) throws ProverException
    {
        if (getSettings().getSemanticOutputStyle() == Settings.LFGXDRT) {
            try {
                de.ukon.lfgxdrt.SemanticExpression lfgFunc = asLfgExpression(func.getSemTerm());
                de.ukon.lfgxdrt.SemanticExpression lfgArg = asLfgExpression(argument.getSemTerm());
                de.ukon.lfgxdrt.SemanticExpression reduced = new de.ukon.lfgxdrt.lambda_elements.FuncApp(lfgFunc, lfgArg);
                if (getSettings().isBetaReduce()) {
                    reduced = reduced.betaReduce();
                }
                LfgxDrtSemanticRepresentation wrapped = new LfgxDrtSemanticRepresentation(reduced);
                return wrapped;
            } catch (Exception e) {
                throw new ProverException("Failed to combine LFGxDRT semantics: " + e.getMessage());
            }
        }
        SemanticRepresentation reducedSem;
        if (getSettings().isBetaReduce()) {
            reducedSem = new FuncApp(func.getSemTerm(), argument.getSemTerm()).betaReduce();
        } else
            reducedSem = new FuncApp(func.getSemTerm(), argument.getSemTerm());

        return reducedSem;

    }

    /** Whether the argument carries every hypothesis the functor's antecedent discharges. */
    public static boolean checkDischarges(Premise functor, Premise argument) {
        for (Premise discharged : ((LLFormula) functor.getGlueTerm()).getLhs().getOrderedDischarges().values()) {
            if (!argument.getGlueTerm().assumptions2.contains(discharged)) {
                return false;
            }
        }
        return true;
    }
}
