package webservice.rest;

import webservice.ServiceInfo;
import Discriminants.ScopeDiscriminant;
import de.ukon.lfgxdrt.SemanticExpression;
import de.ukon.lfgxdrt.DrsParser;
import de.ukon.lfgxdrt.DrsGraphParser;
import de.ukon.lfgxdrt.DrsSequenceMerger;
import de.ukon.lfgxdrt.DrsReasoningCheckBuilder;
import de.ukon.lfgxdrt.ReasoningCheckType;
import de.ukon.lfgxdrt.ReadingRebase;
import de.ukon.lfgxdrt.drs_elements.Collapse;
import de.ukon.lfgxdrt.drs_elements.PresuppositionBox;
import de.ukon.lfgxdrt.drs_elements.DRS;
import de.ukon.lfgxdrt.drs_elements.AnaphoraMapping;
import de.ukon.lfgxdrt.drs_elements.AnaphoraRelation;
import de.ukon.lfgxdrt.drs_elements.DiscourseReferent;
import de.ukon.lfgxdrt.drs_elements.PresuppositionMapping;
import de.ukon.lfgxdrt.drs_elements.PresuppositionRelation;
import glueSemantics.parser.GlueParser;
import glueSemantics.parser.LexicalEntries;
import Discriminants.McDiscriminant;
import glueSemantics.parser.ParserInputException;
import glueSemantics.semantics.MeaningConstructor;
import de.ukon.lfgxdrt.DrsSvgRenderer;
import main.*;
import org.jgrapht.Graph;
import org.jgrapht.graph.DefaultEdge;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.web.client.RestTemplate;
import org.springframework.web.bind.annotation.*;
import prover.*;
import utilities.LexVariableHandler;
import utilities.PrintDRT;
import webservice.rest.dtos.*;
import glueSemantics.linearLogic.Premise;

import java.util.*;
import java.util.logging.Logger;
import java.util.stream.Collectors;

@CrossOrigin
@RestController
public class GswbController {

    @Autowired
    private GswbRedisSessionService gswbRedisSessionService;
    private final static Logger LOGGER = Logger.getLogger(GswbController.class.getName());
    /** How often a batch stores its progress, which the client polls every 15 s. Each save sends
     *  everything composed so far: after every item, the 361-sentence bank sent 1.2 GB. */
    private final static long PROGRESS_SAVE_INTERVAL_MS = 5000;
    private final RestTemplate restTemplate = new RestTemplate();
    {
        // Carry this request's id to LiGER, so its log lines for the call share our tag.
        restTemplate.getInterceptors().add((outgoing, body, execution) -> {
            String id = org.slf4j.MDC.get(webservice.RequestIdFilter.MDC_ID);
            if (id != null) {
                outgoing.getHeaders().set(webservice.RequestIdFilter.HEADER, id);
            }
            return execution.execute(outgoing, body);
        });
    }
    private final String ligerApiUrl = System.getenv().getOrDefault("LIGER_API_URL", "http://localhost:8080");

    public GswbController(){}

    /** That GSWB is up, its version, and whether SWI-Prolog is there; Prolog is not started. */
    @CrossOrigin
    @GetMapping(value = "/health", produces = "application/json")
    public GswbHealth health() {
        boolean prolog = ServiceInfo.onPath("swipl");
        GswbHealth health = new GswbHealth();
        health.status = prolog ? "ok" : "incomplete";
        health.version = ServiceInfo.version();
        health.needs = Map.of("swipl", prolog);
        health.message = prolog ? null : "SWI-Prolog (swipl) was not found: no Prolog DRT output.";
        return health;
    }

    @CrossOrigin
    @PostMapping(value = "/gswb_batch_proof", produces = "application/json", consumes = "application/json")
    public GswbBatchOutput glueBatchDeduce(@RequestBody GswbBatchRequest request) throws Exception {

        RunContext ctx = buildRunContext(request.gswbPreferences);
        GlueParser gp = new GlueParser(ctx.settings);

        HashMap<String, GswbOutput> analyses = new HashMap<>();
        String sessionKey = (request.sessionKey == null || request.sessionKey.isBlank()) ? "last_session" : request.sessionKey;
        StringBuilder reportBuilder = new StringBuilder()
                .append(System.lineSeparator())
                .append("ID:     No of meaning constructors:     Solutions:\n");

        gswbRedisSessionService.clear(sessionKey);

        List<String> ids = sortedBatchKeys(request.items.keySet());
        long started = System.currentTimeMillis();
        int solutions = 0;
        long lastSaved = started;
        LOGGER.info("Batch of " + ids.size() + " item(s), session " + sessionKey);

        for (String id : ids) {
          try (var tag = webservice.RequestIdFilter.item(id)) {
            // The same payload /deduce takes, so a batch parse yields the same per-sentence
            // result -- structure, proofs, per-origin provenance and surface labels
            // included. A batch endpoint is N single calls with shared setup (the run
            // context, the parser, and progressive persistence below); it may not take or
            // return less.
            GswbRequest item = request.items.get(id);
            if (item == null) {
                continue;
            }
            SingleRunResult run = deduceOne(item, ctx, gp, true, false);

            analyses.put(id, run.output);
            solutions += run.countSolutions;

            reportBuilder.append(String.format("%s\t\t%s\t\t\t%s", id, run.noOfMCs, run.countSolutions));
            reportBuilder.append(System.lineSeparator());

            if (System.currentTimeMillis() - lastSaved >= PROGRESS_SAVE_INTERVAL_MS) {
                gswbRedisSessionService.saveBatchOutput(sessionKey, new GswbBatchOutput(new HashMap<>(analyses), reportBuilder.toString()));
                lastSaved = System.currentTimeMillis();
            }
          }
        }

        LOGGER.info("Batch done: " + analyses.size() + " item(s), " + solutions + " solution(s), "
                + (System.currentTimeMillis() - started) + " ms");
        GswbBatchOutput batchOutput = new GswbBatchOutput(analyses, reportBuilder.toString());
        gswbRedisSessionService.saveBatchOutput(sessionKey, batchOutput);
        return batchOutput;
    }

    @CrossOrigin
    @PostMapping(value = "/deduce", produces = "application/json", consumes = "application/json")
    public GswbOutput glueDeduce(@RequestBody GswbRequest request) throws Exception {

        RunContext ctx = buildRunContext(request.gswbPreferences);
        LOGGER.fine("Received /deduce request: proofs="
                + (request.proofs == null ? 0 : request.proofs.size())
                + ", premisesLength=" + (request.premises == null ? 0 : request.premises.length())
                + ", hasStructure=" + (request.structure != null));

        GlueParser gp = new GlueParser(ctx.settings);
        SingleRunResult run = deduceOne(request, ctx, gp, false, true);

        LOGGER.fine("Completed /deduce request: solutions=" + run.output.solutions.size()
                + ", discriminants=" + run.output.discriminants.size());
        return run.output;
    }

    /** One sentence's deduction: the structured-proofs path when the caller supplies
     *  {@code proofs} (one {@link GswbProofInput} per syntactic origin), the flat-premises
     *  path otherwise.
     *
     *  Extracted so {@code /gswb_batch_proof} is literally N of these rather than a
     *  parallel implementation that could only take flat premises. Without a structure and
     *  origins, {@code resolveSurfaceLabel} returns null before it even calls LiGER's
     *  {@code /resolve_source_spans}, so every batch discriminant came back with no
     *  surface label and no origin ids, and every solution id was a bare {@code s0}
     *  repeated across sentences. See
     *  xleplusglue/docs/plans/SHARED_PIPELINE_PLAN.md, Stage 4 and invariant I6.
     */
    private SingleRunResult deduceOne(GswbRequest request, RunContext ctx, GlueParser gp,
                                      boolean batchMode, boolean includeDerivation) throws Exception {
        long started = System.currentTimeMillis();
        SingleRunResult run;
        try {
            run = deduceOneQuietly(request, ctx, gp, batchMode, includeDerivation);
        } catch (Exception e) {
            // The sentence fails, not the request: a batch goes on with the next one, and the
            // caller gets one line saying what failed instead of an empty 500.
            LOGGER.log(java.util.logging.Level.WARNING, "Deduction failed for " + describeInput(request), e);
            GswbOutput failed = new GswbOutput(new ArrayList<>(), "", null, new ArrayList<>());
            failed.failure = oneLine(e);
            run = new SingleRunResult(failed, 0, 0);
        }
        long elapsedMs = System.currentTimeMillis() - started;
        if (run.output != null) {
            run.output.elapsedMs = elapsedMs;
        }
        // One line per deduction, /deduce or batch item alike, like LiGER's per-sentence lines.
        int origins = request.proofs == null || request.proofs.isEmpty() ? 1 : request.proofs.size();
        int discriminants = run.output == null || run.output.discriminants == null ? 0 : run.output.discriminants.size();
        LOGGER.info("Deduced " + describeInput(request) + ": " + run.noOfMCs + " meaning constructor(s) from "
                + origins + " syntactic origin(s), " + run.countSolutions + " solution(s), "
                + discriminants + " discriminant(s), " + elapsedMs + " ms");
        return run;
    }

    /** An exception as one line for the user: its message's first line, else its type. */
    static String oneLine(Throwable e) {
        String message = e.getMessage();
        String first = message == null ? "" : message.strip().lines().findFirst().orElse("").strip();
        if (first.isEmpty()) {
            first = e.getClass().getSimpleName();
        }
        return first.length() > 200 ? first.substring(0, 197) + "..." : first;
    }

    /** The sentence(s) a deduction is about, for its log line: the structure's text, quoted;
     *  a sequence ('A.' 'B.') as A. | B. -- unless the deduction proves one sentence's part of
     *  a sequence, which is named on its own (see describeSequencePart). */
    private static String describeInput(GswbRequest request) {
        String part = describeSequencePart(request.proofs);
        if (part != null) {
            return part;
        }
        Object text = request.structure == null ? null : request.structure.get("text");
        if ((text == null || text.toString().isBlank()) && request.proofs != null) {
            text = request.proofs.stream()
                    .map(proof -> proof.structure == null ? null : proof.structure.get("text"))
                    .filter(value -> value != null && !value.toString().isBlank())
                    .findFirst().orElse(null);
        }
        if (text == null || text.toString().isBlank()) {
            return "(no text)";
        }
        return quoted(text.toString());
    }

    /** A deduction of one sentence's part of a sequence proves that sentence alone, though its
     *  structure is the whole sequence's: named by the sentence's text and its place, e.g.
     *  "Every Swede is a Scandinavian." (part 2 of 3). Null unless every proof carries the same
     *  sentence and a sequence of more than one. */
    private static String describeSequencePart(List<GswbProofInput> proofs) {
        if (proofs == null || proofs.isEmpty()) {
            return null;
        }
        Object text = proofs.get(0).sentenceAnalysis == null ? null : proofs.get(0).sentenceAnalysis.get("text");
        if (text == null || text.toString().isBlank()) {
            return null;
        }
        for (GswbProofInput proof : proofs) {
            if (proof.sentenceAnalysis == null || !text.equals(proof.sentenceAnalysis.get("text"))) {
                return null;
            }
        }
        Object sentences = proofs.get(0).sequenceAnalysis == null ? null : proofs.get(0).sequenceAnalysis.get("sentences");
        if (!(sentences instanceof List<?> list) || list.size() < 2) {
            return null;
        }
        Object id = proofs.get(0).sentenceAnalysis.get("id");
        int index = -1;
        for (int i = 0; i < list.size() && index < 0; i++) {
            if (list.get(i) instanceof Map<?, ?> sentence
                    && (id != null ? id.equals(sentence.get("id")) : text.equals(sentence.get("text")))) {
                index = i;
            }
        }
        return quoted(text.toString()) + (index < 0 ? " (part of " : " (part " + (index + 1) + " of ")
                + list.size() + ")";
    }

    private static String quoted(String text) {
        String oneLine = text.replaceAll("\\s+", " ").trim()
                .replace("' '", " | ").replaceAll("^'|'$", "");
        return "\"" + (oneLine.length() > 120 ? oneLine.substring(0, 117) + "..." : oneLine) + "\"";
    }

    /** One deduction, on a variable pool of its own: parsing registers the meaning constructors'
     *  variables in it and the prover draws fresh names from it, so it is emptied before the
     *  parse and after the run, also when the run fails. */
    private SingleRunResult deduceOneQuietly(GswbRequest request, RunContext ctx, GlueParser gp,
                                             boolean batchMode, boolean includeDerivation) throws Exception {
        LexVariableHandler.resetVars();
        try {
            return parseAndRun(request, ctx, gp, batchMode, includeDerivation);
        } finally {
            LexVariableHandler.resetVars();
        }
    }

    private SingleRunResult parseAndRun(GswbRequest request, RunContext ctx, GlueParser gp,
                                        boolean batchMode, boolean includeDerivation) throws Exception {
        if (request.proofs != null && !request.proofs.isEmpty()) {
            ParsedProofInputs parsed = parseProofInputs(request.proofs, gp);
            LOGGER.fine("Parsed structured proof inputs: records=" + request.proofs.size()
                    + ", mcSets=" + parsed.entries.lexicalEntries.size()
                    + ", origins=" + parsed.origins.size());
            return runAndFormatSingle(parsed.entries, parsed.origins, parsed.stageGraphs,
                    ctx, batchMode, includeDerivation, request.structure);
        }
        InputOutputProcessor.process(request.premises);
        String input = InputOutputProcessor.translate(request.premises);
        return runAndFormatSingle(input, ctx, gp, batchMode, includeDerivation, request.structure);
    }

    @CrossOrigin
    @PostMapping(value = "/generate_pcdrs", produces = "application/json", consumes = "application/json")
    public GswbPcdrsOutput generatePcdrs(@RequestBody GswbPcdrsRequest request) throws Exception {
        if (request == null || (!hasCanonicalGraph(request.mergedStructure)
                && (request.semantic == null || request.semantic.isBlank()))) {
            throw new IllegalArgumentException("A semantic DRS or canonical graph is required to generate PCDRS solutions.");
        }
        if (request.rulesApplied == null) {
            throw new IllegalArgumentException("rulesApplied is required: whether the post-processing rules ran over the structure.");
        }
        if (request.includeSvg == null) {
            throw new IllegalArgumentException("includeSvg is required: whether the readings are rendered to SVG.");
        }

        LOGGER.info("PCDRS request received: parentSolutionId=" + request.parentSolutionId
                + ", mergedStructureKeys="
                + (request.mergedStructure == null ? 0 : request.mergedStructure.keySet().size()));
        LOGGER.fine("PCDRS request semantic: " + request.semantic
                + ", mergedStructureKeys="
                + (request.mergedStructure == null ? "[]" : request.mergedStructure.keySet()));

        SemanticExpression expression = hasCanonicalGraph(request.mergedStructure)
                ? DrsGraphParser.parse(request.mergedStructure)
                : new DrsParser().parse(request.semantic).expression;
        // Merges anywhere, a p-box's included (a relative clause makes its content a chain).
        expression = expression.resolveMerges();
        if (!(expression instanceof DRS drs)) {
            throw new IllegalArgumentException("PCDRS generation requires a DRS semantic expression.");
        }

        LinkedHashMap<String, String> nodeNames = extractNodeNames(request.mergedStructure);
        LOGGER.fine("PCDRS semantic node names: " + nodeNames);
        // The rules' candidates (I5), by the NAME the graph gives referents and states, which is
        // what the PCDRS prints: antecedents of pronouns and bind referents, accommodation sites
        // of p-boxes. Without rules there are none: the default reading.
        LinkedHashMap<String, LinkedHashSet<String>> candidates = extractFacts(request.mergedStructure, nodeNames, "POSSIBLE-ANT");
        LinkedHashMap<String, LinkedHashSet<String>> sites = extractFacts(request.mergedStructure, nodeNames, "POSSIBLE-ACC");
        LOGGER.fine("PCDRS rulesApplied=" + request.rulesApplied + ", possible-ant candidates: " + candidates
                + ", possible-acc sites: " + sites);
        String parentId = request.parentSolutionId == null || request.parentSolutionId.isBlank()
                ? "solution"
                : request.parentSolutionId;
        List<Reading> readings;
        try {
            readings = request.rulesApplied ? readings(drs, candidates, sites) : List.of(defaultReading(drs));
        } catch (IllegalStateException e) {
            // A p-box the rules give neither a site nor a binder, or a pronoun no resolution:
            // no reading, and it says why.
            GswbSolution solution = new GswbSolution(null, parentId + "-pcdrs-1");
            solution.rejection = e.getMessage();
            GswbPcdrsOutput output = new GswbPcdrsOutput(request.parentSolutionId, new ArrayList<>());
            output.rejected = new ArrayList<>(List.of(solution));
            LOGGER.info("PCDRS readings: none, " + e.getMessage());
            return output;
        }
        LOGGER.info("PCDRS readings: " + readings.size());
        // Which pronoun-antecedent pairs the rules call bound (one complex condition), and which
        // A: keys are bind referents rather than pronouns: for each reading's profile (N4).
        LinkedHashMap<String, LinkedHashSet<String>> boundAntecedents = extractFacts(request.mergedStructure, nodeNames, "BOUND-ANT");
        Set<String> bindReferents = drs.presuppositions().stream().flatMap(box -> box.bindReferents().stream())
                .collect(Collectors.toSet());
        // D1: the alternatives every reading holds, keyed by the heads' spans in the text.
        List<String> warnings = new ArrayList<>();
        PragmaticChoices pragmaticChoices = request.rulesApplied
                ? pragmaticChoices(request.mergedStructure, drs, warnings) : null;

        List<GswbSolution> solutions = new ArrayList<>();
        List<GswbSolution> rejected = new ArrayList<>();
        // I10: readings with the same collapse and the same P: are one reading; of those, the one
        // whose links name the nearest antecedents (D10), else the first.
        Map<String, Integer> meanings = new HashMap<>();
        Map<String, Integer> distances = new HashMap<>();
        Map<String, String> boxOf = drs.boxes();
        int same = 0;
        for (Reading reading : readings) {
            AnaphoraMapping mapping = toAnaphoraMapping(reading.anaphora());
            PresuppositionMapping presuppositions = new PresuppositionMapping();
            reading.sites().forEach((presupposition, site) ->
                    presuppositions.addRelation(new PresuppositionRelation(presupposition, site)));
            int branch = solutions.size() + rejected.size() + 1;
            String id = parentId + "-pcdrs-" + branch;
            try {
                // The rules name a box by its first state (I10). Another state of a box is no
                // valid site: at a later sentence's top it would print as in situ, which the
                // checks rebase into the hypothesis's own box (I11), not the global one.
                reading.sites().forEach((presupposition, site) -> {
                    String first = boxOf.getOrDefault(site, site);
                    if (!site.equals(presupposition) && !first.equals(site)) {
                        throw new IllegalStateException(presupposition + ": the rules give the site " + site
                                + ", which is not the first state of its box; they name a box by its first state ("
                                + first + ")");
                    }
                });
                // LiGER names referents as the graph does, which is as the PCDRS prints them. P:
                // gets an entry for every p-box, a bound one's derived from A: (I6).
                DRS pcdrs = drs.withAnaphoraMapping(mapping).bindAnaphoraMappingByPrintedNames()
                        .withPresuppositionMapping(presuppositions).withCompletePresuppositionMapping();
                String semantic = pcdrs.toString();
                // As the PCDRS prints it: the pronoun with its state, the antecedent read on its path.
                String printedMapping = pcdrs.anaphoraMapping == null ? mapping.toString() : pcdrs.anaphoraMapping.toString();
                String svg = request.includeSvg ? new DrsSvgRenderer().toSvg(pcdrs) : null;
                // The collapse renumbers the referents it shares with the PCDRS: print first.
                Collapse collapse = pcdrs.collapse();
                String meaning = collapse.drs().toString() + " " + pcdrs.presuppositionMapping;
                int distance = linkDistance(reading.anaphora());
                Integer kept = meanings.get(meaning);
                if (kept != null) {
                    same++;
                    if (distance >= distances.get(meaning)) {
                        continue;
                    }
                    id = solutions.get(kept).id;
                }
                GswbSolution solution = new GswbSolution(svg, id, drs.getSourceIndex(), null, semantic);
                solution.anaphoraMapping = printedMapping;
                solution.anaphoraRelations = AnaphoraMappingConverter.toDto(mapping);
                solution.presuppositionMapping = pcdrs.presuppositionMapping.toString();
                solution.collapseReport = collapse.reportText();
                solution.collapseSteps = steps(collapse);
                solution.pragmaticProfile = profile(reading.anaphora(), bindReferents, boundAntecedents,
                        collapse.resolutions());
                if (pragmaticChoices != null) {
                    try {
                        solution.choices = pragmaticChoices.of(reading.anaphora(), collapse.resolutions());
                    } catch (IllegalStateException e) {
                        warnings.add(id + ": no pragmatic choices, " + e.getMessage());
                    }
                }
                if (kept != null) {
                    solutions.set(kept, solution);
                } else {
                    meanings.put(meaning, solutions.size());
                    solutions.add(solution);
                }
                distances.put(meaning, distance);
                LOGGER.fine("PCDRS reading " + id + ": " + semantic + " -- " + solution.collapseReport);
            } catch (IllegalStateException e) {
                // I7: a reading that fails a check is rejected, and says so; it is not a branch.
                GswbSolution solution = new GswbSolution(null, id);
                // The rules' names, with their states: a rejected binding may name an antecedent
                // off the pronoun's path, which a plain name cannot.
                solution.anaphoraMapping = mapping.toString();
                solution.presuppositionMapping = presuppositions.toString();
                solution.rejection = e.getMessage();
                rejected.add(solution);
                LOGGER.fine("PCDRS reading " + id + " rejected: " + e.getMessage());
            }
        }
        LOGGER.info("PCDRS readings: accepted=" + solutions.size() + ", rejected=" + rejected.size()
                + ", same as an accepted one=" + same);
        GswbPcdrsOutput output = new GswbPcdrsOutput(request.parentSolutionId, solutions);
        output.rejected = rejected;
        output.warnings = warnings;
        warnings.forEach(warning -> LOGGER.warning("PCDRS choices: " + warning));
        return output;
    }

    /** [[start, end], ...] as /drs_provenance writes spans. */
    private static List<int[]> spans(Object raw) {
        List<int[]> spans = new ArrayList<>();
        if (raw instanceof List<?> values) {
            for (Object span : values) {
                if (span instanceof List<?> pair && pair.size() == 2) {
                    spans.add(new int[]{((Number) pair.get(0)).intValue(), ((Number) pair.get(1)).intValue()});
                }
            }
        }
        return spans;
    }

    /** D10: how far a reading's links reach back, by state number (I3: a smaller number is
     *  earlier); of readings that are one (I10), the one with the nearest antecedents is kept. */
    private static int linkDistance(Map<String, String> anaphora) {
        int distance = 0;
        for (Map.Entry<String, String> link : anaphora.entrySet()) {
            Integer from = stateNumber(link.getKey());
            Integer to = stateNumber(link.getValue());
            if (from != null && to != null) {
                distance += from - to;
            }
        }
        return distance;
    }

    private static Integer stateNumber(String qualifiedName) {
        int colon = qualifiedName.indexOf(':');
        if (colon < 2 || qualifiedName.charAt(0) != 's') {
            return null;
        }
        try {
            return Integer.parseInt(qualifiedName.substring(1, colon));
        } catch (NumberFormatException e) {
            return null;
        }
    }

    /** The referents of the structure keyed by their heads' spans, from LiGER's /drs_provenance
     *  over the rule-annotated structure (syntax and DRS graph in one); null, with a warning,
     *  where LiGER cannot describe them (D1). */
    private PragmaticChoices pragmaticChoices(LinkedHashMap<String, Object> structure, DRS drs, List<String> warnings) {
        if (structure == null || !(structure.get("constraints") instanceof List<?> constraints) || constraints.isEmpty()) {
            warnings.add("no pragmatic choices: the structure holds no syntax and DRS graph to key referents by");
            return null;
        }
        try {
            Map<String, Object> request = new LinkedHashMap<>();
            request.put("syntax", structure);
            request.put("drs", structure);
            Map<?, ?> response = restTemplate.postForObject(ligerApiUrl + "/drs_provenance", request, Map.class);
            Map<String, PragmaticChoices.Referent> referents = new LinkedHashMap<>();
            if (response != null && response.get("referents") instanceof List<?> values) {
                for (Object value : values) {
                    if (value instanceof Map<?, ?> referent && referent.get("label") instanceof String label) {
                        Object text = referent.get("lexicalText");
                        List<String> names = referent.get("names") instanceof List<?> values2
                                ? values2.stream().map(String::valueOf).toList() : List.of();
                        referents.put(label, new PragmaticChoices.Referent(spans(referent.get("lexicalSpans")),
                                text == null ? label : text.toString(), names));
                    }
                }
            }
            if (referents.isEmpty()) {
                warnings.add("no pragmatic choices: /drs_provenance describes no referent");
                return null;
            }
            Map<String, PragmaticChoices.State> states = new LinkedHashMap<>();
            if (response.get("states") instanceof List<?> values) {
                for (Object value : values) {
                    if (value instanceof Map<?, ?> state && state.get("label") instanceof String label) {
                        Object enteredBy = state.get("enteredBy");
                        Object parent = state.get("parent");
                        Object text = state.get("text");
                        states.put(label, new PragmaticChoices.State(enteredBy == null ? null : enteredBy.toString(),
                                parent == null ? null : parent.toString(), spans(state.get("spans")),
                                text == null ? "" : text.toString()));
                    }
                }
            }
            return new PragmaticChoices(referents, drs.presuppositions(), states);
        } catch (Exception e) {
            warnings.add("no pragmatic choices: /drs_provenance failed: " + e.getMessage());
            return null;
        }
    }

    /** N4: a reading's choices counted per cell -- pronouns bound (BOUND-ANT), referential or
     *  unbound; p-boxes bound or accommodated, by the depth of their site. */
    private static PragmaticProfileDto profile(Map<String, String> anaphora, Set<String> bindReferents,
                                               Map<String, LinkedHashSet<String>> boundAntecedents,
                                               List<Collapse.Resolution> resolutions) {
        PragmaticProfileDto profile = new PragmaticProfileDto();
        anaphora.forEach((pronoun, antecedent) -> {
            if (!bindReferents.contains(pronoun)) {
                profile.pronouns["/".equals(antecedent) ? 2
                        : boundAntecedents.getOrDefault(pronoun, new LinkedHashSet<>()).contains(antecedent) ? 0 : 1]++;
            }
        });
        for (Collapse.Resolution resolution : resolutions) {
            (resolution.bound() ? profile.binding : profile.accommodation)[resolution.depth().ordinal()]++;
        }
        return profile;
    }

    private static CollapseStepsDto steps(Collapse collapse) {
        CollapseStepsDto steps = new CollapseStepsDto();
        for (Collapse.Resolution resolution : collapse.resolutions()) {
            CollapseStepsDto.Resolution dto = new CollapseStepsDto.Resolution();
            dto.presupposition = resolution.presupposition();
            dto.bound = resolution.bound();
            dto.site = resolution.site();
            dto.depth = resolution.depth().name();
            dto.bindings = renamings(resolution.bindings());
            steps.resolutions.add(dto);
        }
        steps.renamed = renamings(collapse.renamed());
        return steps;
    }

    private static List<CollapseStepsDto.Renaming> renamings(List<Collapse.Renaming> renamings) {
        return renamings.stream().map(renaming -> new CollapseStepsDto.Renaming(renaming.from(), renaming.to()))
                .collect(Collectors.toCollection(ArrayList::new));
    }

    /** A reading's choices (I10): antecedents by pronoun or bind referent, sites by p-box. */
    private record Reading(LinkedHashMap<String, String> anaphora, LinkedHashMap<String, String> sites) {

        Reading with(Reading choice) {
            LinkedHashMap<String, String> anaphora = new LinkedHashMap<>(this.anaphora);
            anaphora.putAll(choice.anaphora);
            LinkedHashMap<String, String> sites = new LinkedHashMap<>(this.sites);
            sites.putAll(choice.sites);
            return new Reading(anaphora, sites);
        }
    }

    /**
     * Every reading (I10): one choice for every pronoun -- one of the resolutions the rules give
     * it, an antecedent or unbound ({@code x POSSIBLE-ANT u}, {@code u UNBOUND true}: {@code a(x,/)}; N3) -- and for every p-box: a site the rules give,
     * as they give it (they name a box by its first state: a chain is one box, its segments
     * included, so a later sentence's top level is the global box), in situ when it is the
     * host's box, or a binder for each of its bind
     * referents. A binder does not suppress accommodation. GSWB adds no resolution of its own
     * (I5): a p-box the rules give neither a site nor a binder, or a pronoun no resolution, is an error. The collapse decides which readings stand.
     */
    private List<Reading> readings(DRS drs, LinkedHashMap<String, LinkedHashSet<String>> antecedents,
                                   LinkedHashMap<String, LinkedHashSet<String>> sites) {
        List<PresuppositionBox> boxes = drs.presuppositions();
        Map<String, String> siteOf = drs.sites();
        Map<String, String> boxOf = drs.boxes();
        Set<String> bindReferents = boxes.stream().flatMap(box -> box.bindReferents().stream())
                .collect(Collectors.toSet());
        List<List<Reading>> choicePoints = new ArrayList<>();
        Set<String> pronouns = new LinkedHashSet<>(drs.pronouns());
        antecedents.keySet().stream().filter(name -> !bindReferents.contains(name)).forEach(pronouns::add);
        for (String pronoun : pronouns) {
            List<String> choices = new ArrayList<>(antecedents.getOrDefault(pronoun, new LinkedHashSet<>()));
            if (choices.isEmpty()) {
                throw new IllegalStateException(pronoun + ": the rules give it no resolution, neither an antecedent nor unbound");
            }
            choicePoints.add(choices.stream().map(antecedent -> new Reading(
                    new LinkedHashMap<>(Map.of(pronoun, antecedent)), new LinkedHashMap<>())).toList());
        }
        for (PresuppositionBox box : boxes) {
            List<Reading> choices = new ArrayList<>();
            String hostBox = boxOf.getOrDefault(box.host(), box.host());
            String inSitu = inSitu(box, siteOf, boxOf);
            // Every site the rules give, as they give it (I5): the rules name a box by its first
            // state. The host's box is in situ, written p(s,s) where the host opens it, and first.
            Set<String> offered = new HashSet<>();
            for (String site : sites.getOrDefault(box.label(), new LinkedHashSet<>())) {
                if (offered.add(site)) {
                    Reading choice = new Reading(new LinkedHashMap<>(), new LinkedHashMap<>(Map.of(box.label(),
                            site.equals(hostBox) ? inSitu : site)));
                    choices.add(site.equals(hostBox) ? 0 : choices.size(), choice);
                }
            }
            if (!box.bindReferents().isEmpty() && box.bindReferents().stream().allMatch(antecedents::containsKey)) {
                LinkedHashMap<String, LinkedHashSet<String>> binders = new LinkedHashMap<>();
                box.bindReferents().forEach(referent -> binders.put(referent, antecedents.get(referent)));
                for (LinkedHashMap<String, String> binding : expandAnaphoraMappings(binders)) {
                    choices.add(new Reading(binding, new LinkedHashMap<>()));
                }
            }
            if (choices.isEmpty()) {
                throw new IllegalStateException(box.label() + ": the rules give it no accommodation site and no binder");
            }
            choicePoints.add(choices);
        }
        List<Reading> readings = List.of(new Reading(new LinkedHashMap<>(), new LinkedHashMap<>()));
        for (List<Reading> choices : choicePoints) {
            List<Reading> next = new ArrayList<>();
            for (Reading partial : readings) {
                for (Reading choice : choices) {
                    next.add(partial.with(choice));
                }
            }
            readings = next;
        }
        return readings;
    }

    /** The reading without post-processing: every p-box in situ, every pronoun unbound (N3). */
    private static Reading defaultReading(DRS drs) {
        Map<String, String> siteOf = drs.sites();
        Map<String, String> boxOf = drs.boxes();
        LinkedHashMap<String, String> anaphora = new LinkedHashMap<>();
        drs.pronouns().forEach(pronoun -> anaphora.put(pronoun, "/"));
        LinkedHashMap<String, String> sites = new LinkedHashMap<>();
        drs.presuppositions().forEach(box -> sites.put(box.label(), inSitu(box, siteOf, boxOf)));
        return new Reading(anaphora, sites);
    }

    /** In situ is the host's box. A host in a later segment of its box (the top level of a later
     *  sentence) names the box's first state: the checks rebase p(s,s) in situ, into that
     *  sentence's own box (I11), where the discourse means the global one. */
    private static String inSitu(PresuppositionBox box, Map<String, String> siteOf, Map<String, String> boxOf) {
        String hostBox = boxOf.getOrDefault(box.host(), box.host());
        return hostBox.equals(siteOf.getOrDefault(box.host(), box.host())) ? box.label() : hostBox;
    }

    /** Renders PCDRS branches to the SVG /generate_pcdrs produced for them (see PcdrsRenderer
     *  for which semantic to send), so a client can show rendered branches without persisting
     *  every SVG. One request for many branches;
     *  an item that cannot be parsed or rendered comes back with no `solution` rather than
     *  failing the batch. */
    @CrossOrigin
    @PostMapping(value = "/render_pcdrs", produces = "application/json", consumes = "application/json")
    public GswbPcdrsOutput renderPcdrs(@RequestBody GswbRenderPcdrsRequest request) {
        List<GswbSolution> solutions = new ArrayList<>();
        List<GswbRenderPcdrsRequest.Item> items = request == null || request.items == null ? List.of() : request.items;
        for (GswbRenderPcdrsRequest.Item item : items) {
            String svg = null;
            try {
                svg = PcdrsRenderer.toSvg(item.semantic, item.anaphoraRelations);
            } catch (Exception e) {
                LOGGER.warning("Could not render PCDRS " + item.id + ": " + e.getMessage());
            }
            GswbSolution solution = new GswbSolution(svg, item.id, null, null, item.semantic);
            solution.anaphoraRelations = item.anaphoraRelations;
            solutions.add(solution);
        }
        LOGGER.info("PCDRS render complete: items=" + items.size()
                + ", rendered=" + solutions.stream().filter(solution -> solution.solution != null).count());
        return new GswbPcdrsOutput(null, solutions);
    }

    @CrossOrigin
    @PostMapping(value = "/collapse_anaphora", produces = "application/json", consumes = "application/json")
    public GswbSolution collapseAnaphora(@RequestBody GswbCollapseAnaphoraRequest request) throws Exception {
        if (request == null || request.semantic == null || request.semantic.isBlank()) {
            throw new IllegalArgumentException("A PCDRS semantic is required to collapse anaphora.");
        }

        LOGGER.info("Collapse request received: parentSolutionId=" + request.parentSolutionId);
        LOGGER.fine("Collapse request semantic: " + request.semantic);
        // A PCDRS prints its merge chain (I2), which reads back as a merge to resolve; its A: and
        // P: come inline.
        SemanticExpression expression = new DrsParser().parse(request.semantic).expression.resolveMerges();
        if (!(expression instanceof DRS pcdrs)) {
            throw new IllegalArgumentException("The collapse requires a DRS semantic expression.");
        }
        String parentId = request.parentSolutionId == null || request.parentSolutionId.isBlank()
                ? "solution"
                : request.parentSolutionId;
        GswbSolution result;
        try {
            Collapse collapse = pcdrs.collapse();
            result = new GswbSolution(new DrsSvgRenderer().toSvg(collapse.drs()), parentId + "-collapsed",
                    collapse.drs().getSourceIndex(), null, collapse.drs().toString());
            result.collapseReport = collapse.reportText();
            result.collapseSteps = steps(collapse);
        } catch (IllegalStateException e) {
            // I7: the reading is rejected, and says why; nothing falls back to another one.
            result = new GswbSolution(null, parentId + "-collapsed");
            result.rejection = e.getMessage();
        }
        LOGGER.info("Collapse complete: solutionId=" + result.id + (result.rejection == null ? ""
                : ", rejected: " + result.rejection));
        return result;
    }

    /**
     * The collapse and TPTP translation of one reading's reasoning items, in one request: the
     * discourse ("sequence", the PCDRS with its A: and P: inline), the prior on its own
     * ("context") and the four checks. The reading is the discourse's (I11): each check gets it
     * rebased ({@link ReadingRebase}), the context Q's own part of it. An item whose collapse
     * rejects the reading comes back without TPTP and says why; nothing falls back.
     */
    @CrossOrigin
    @PostMapping(value = "/collapse_and_tptp_batch", produces = "application/json", consumes = "application/json")
    public GswbCollapseAndTptpBatchOutput collapseAndTptpBatch(@RequestBody GswbCollapseAndTptpBatchRequest request) throws Exception {
        if (request == null || request.items == null || request.items.isEmpty()) {
            throw new IllegalArgumentException("At least one semantic item is required to collapse and translate.");
        }
        Map<String, DRS> parsed = new LinkedHashMap<>();
        for (GswbTptpBatchItem item : request.items) {
            if (item == null || item.name == null || item.semantic == null || item.semantic.isBlank()) {
                throw new IllegalArgumentException("Every batch item requires a name and a non-blank semantic.");
            }
            // Resolving is how a merge is translated, also one inside a condition (the antecedent
            // of "every" in a prior sent with resolveDrs off); a resolved DRS stays as it is.
            if (!(new DrsParser().parse(item.semantic).expression.resolveMerges() instanceof DRS drs)) {
                throw new IllegalArgumentException("Batch item " + item.name + " is no DRS.");
            }
            parsed.put(item.name, drs);
        }
        DRS discourse = parsed.get("sequence");

        LinkedHashMap<String, GswbTptpBatchResult> results = new LinkedHashMap<>();
        for (Map.Entry<String, DRS> item : parsed.entrySet()) {
            GswbTptpBatchResult result = new GswbTptpBatchResult();
            try {
                DRS reading = item.getValue();
                ReasoningCheckType check = checkType(item.getKey());
                if (discourse != null && check != null) {
                    ReadingRebase.Rebased rebased = ReadingRebase.intoCheck(discourse, reading, check);
                    reading = rebased.reading();
                    result.stateMap = rebased.states();
                } else if (discourse != null && "context".equals(item.getKey())) {
                    reading = ReadingRebase.intoContext(discourse, reading);
                }
                result.anaphoraMapping = reading.anaphoraMapping == null ? null : reading.anaphoraMapping.toString();
                result.presuppositionMapping = reading.presuppositionMapping == null ? null
                        : reading.presuppositionMapping.toString();
                // A pronoun the reading says nothing about is read as a new referent (I7.4); named here.
                List<DiscourseReferent> unresolved = new ArrayList<>();
                DRS marked = reading.withoutUnmappedAnaphora(unresolved);
                result.unresolvedPronouns = unresolved.stream().map(DiscourseReferent::toSimpleString).toList();
                Collapse collapse = marked.collapse();
                result.collapseReport = collapse.reportText();
                result.semantic = collapse.drs().toString();
                result.tptp = collapse.drs().toTPTPString(request.typed);
            } catch (IllegalStateException e) {
                result.tptp = "";
                result.rejection = e.getMessage();
                LOGGER.warning("Collapse/TPTP batch item rejected for parentSolutionId=" + request.parentSolutionId
                        + ", item=" + item.getKey() + ": " + e.getMessage());
            }
            results.put(item.getKey(), result);
        }

        // One line per call, counts and ids only: this endpoint runs once per reading, so
        // anything DRS-bearing here belongs at FINE.
        LOGGER.info("Collapse/TPTP batch complete: parentSolutionId=" + request.parentSolutionId
                + ", items=" + results.size()
                + ", translated=" + results.values().stream().filter(result -> !result.tptp.isBlank()).count()
                + ", unresolvedPronouns=" + results.values().stream()
                        .mapToInt(result -> result.unresolvedPronouns.size()).sum());

        GswbCollapseAndTptpBatchOutput output = new GswbCollapseAndTptpBatchOutput();
        output.parentSolutionId = request.parentSolutionId;
        output.results = results;
        return output;
    }

    /** The check a batch item named {@code name} is, or null. */
    private static ReasoningCheckType checkType(String name) {
        return Arrays.stream(ReasoningCheckType.values())
                .filter(type -> type.externalName().equals(name)).findFirst().orElse(null);
    }

    @CrossOrigin
    @PostMapping(value = "/merge_sequence_semantics", produces = "application/json", consumes = "application/json")
    public GswbSolution mergeSequenceSemantics(@RequestBody GswbSequenceMergeRequest request) throws Exception {
        if (request == null || request.parts == null || request.parts.isEmpty()) {
            throw new IllegalArgumentException("A sequence merge needs its ordered semantic parts");
        }
        List<SemanticExpression> expressions = new ArrayList<>();
        for (GswbSemanticMergePart part : request.parts) {
            if (part == null || (part.graph == null && (part.semantic == null || part.semantic.isBlank()))) {
                throw new IllegalArgumentException("Every sequence part requires a semantic graph or semantic text");
            }
            if (part.graph == null && part.sourceIndexOffset != 0) {
                throw new IllegalArgumentException("A sequence part with a sourceIndexOffset requires its"
                        + " semantic graph: the semantic text carries no source indices to move");
            }
            SemanticExpression expression = part.graph != null
                    ? DrsGraphParser.parse(withSourceIndexOffset(part.graph, part.sourceIndexOffset))
                    : new DrsParser().parse(part.semantic).expression;
            expressions.add(expression);
            LOGGER.fine("Sequence part reconstructed: source=" + expression.getSourceIndex()
                    + ", representation=" + (part.graph != null ? "graph" : "semantic")
                    + ", expression=" + expression);
        }

        SemanticExpression merged = DrsSequenceMerger.merge(expressions);
        SemanticExpression resolvedExpression = merged.resolveMerges();
        if (!(resolvedExpression instanceof DRS resolved)) {
            throw new IllegalStateException("Sequence merge did not resolve to a DRS");
        }
        SemanticExpression displayExpression = mergeForDisplay(expressions, request.resolveDrs);
        LOGGER.fine("Sequence display expression: resolveEach=" + request.resolveDrs
                + ", expression=" + displayExpression);

        GswbSemanticMergePart lastPart = request.parts.get(request.parts.size() - 1);
        GswbSolution output = new GswbSolution();
        output.id = compositeSemanticId(request.parts);
        output.sourceIndex = merged.getSourceIndex();
        output.solutionKey = request.solutionKey != null
                ? request.solutionKey : lastPart.syntacticOrigin;
        output.mcSetId = request.mcSetId != null ? request.mcSetId : lastPart.mcSetId;
        output.proofId = lastPart.proofId;
        output.semanticAnalysis = mergedAnalysis(output, displayExpression, resolved);
        output.synSemMapping.put(compositeSyntaxId(request.parts), List.of(output.id));
        return output;
    }

    /** {@code graph} with every node's {@code SRC iN}, and the graph's {@code sourceIndex},
     *  moved by {@code offset}: within a sequence a sentence's meaning constructors are its own
     *  with their indices shifted by the part's offset (LiGER's {@code shiftSourceIndexes}), and
     *  a derived reading carries that index nowhere else. A copy; the request is left as sent. */
    @SuppressWarnings("unchecked")
    static LinkedHashMap<String, Object> withSourceIndexOffset(LinkedHashMap<String, Object> graph, int offset) {
        if (offset == 0) {
            return graph;
        }
        LinkedHashMap<String, Object> moved = new LinkedHashMap<>(graph);
        if (graph.get("nodes") instanceof List<?> nodes) {
            List<Object> movedNodes = new ArrayList<>();
            for (Object node : nodes) {
                if (node instanceof Map<?, ?> values && values.get("avp") instanceof Map<?, ?> avp
                        && avp.get("SRC") != null) {
                    LinkedHashMap<String, Object> movedAvp = new LinkedHashMap<>((Map<String, Object>) avp);
                    movedAvp.put("SRC", movedSourceIndex(avp.get("SRC"), offset));
                    LinkedHashMap<String, Object> movedNode = new LinkedHashMap<>((Map<String, Object>) values);
                    movedNode.put("avp", movedAvp);
                    movedNodes.add(movedNode);
                } else {
                    movedNodes.add(node);
                }
            }
            moved.put("nodes", movedNodes);
        }
        if (graph.get("sourceIndex") != null) {
            moved.put("sourceIndex", movedSourceIndex(graph.get("sourceIndex"), offset));
        }
        return moved;
    }

    private static String movedSourceIndex(Object value, int offset) {
        String index = String.valueOf(value);
        if (!index.matches("i\\d+")) {
            throw new IllegalArgumentException("Cannot move source index '" + index + "': not of the form iN");
        }
        return "i" + (Integer.parseInt(index.substring(1)) + offset);
    }

    private SemanticExpression mergeForDisplay(List<SemanticExpression> expressions, boolean resolveEach) {
        List<SemanticExpression> displayParts = resolveEach
                ? expressions.stream().map(SemanticExpression::resolveMerges).toList()
                : expressions;
        return DrsSequenceMerger.merge(displayParts);
    }

    /** The merged syntax id: the parts' syntax ids (their syntacticOrigin) joined, in order --
     *  what the client builds for the same parts (compositeAnalysisId). */
    private String compositeSyntaxId(List<GswbSemanticMergePart> parts) {
        return compositeId(parts.stream().map(part -> part.syntacticOrigin).toList(), "syntacticOrigin");
    }

    /** Semantic identity is derived from the ordered parent semantic IDs. */
    private String compositeSemanticId(List<GswbSemanticMergePart> parts) {
        return compositeId(parts.stream().map(part -> part.id).toList(), "id");
    }

    /** A composite id: the parts' ids joined by '+', in order. Every part needs one: a blank id
     *  is an error, never dropped or replaced by another of the part's ids (clean-up D5). */
    static String compositeId(List<String> ids, String field) {
        for (int index = 0; index < ids.size(); index++) {
            String id = ids.get(index);
            if (id == null || id.isBlank()) {
                throw new IllegalArgumentException("Sequence part " + (index + 1) + " has no " + field
                        + ": a merged id is its parts' ids joined");
            }
        }
        return String.join("+", ids);
    }

    /** A merge's reading, sent once as its semanticAnalysis: the display expression as text
     *  and SVG, the resolved DRS as graph. LFGxDRT by construction -- sequencing is only
     *  exposed for that semantic type. */
    private GswbSemanticAnalysis mergedAnalysis(GswbSolution solution, SemanticExpression display, DRS resolved) {
        return new GswbSemanticAnalysis(
                solution.solutionKey,
                solution.id,
                display.toString(),
                null,
                resolved.toJson(),
                SemanticModel.LFGXDRT.value(),
                new DrsSvgRenderer().toSvg(display));
    }

    @CrossOrigin
    @PostMapping(value = "/reasoning_check_asts", produces = "application/json", consumes = "application/json")
    public GswbReasoningCheckAstsOutput reasoningCheckAsts(@RequestBody GswbReasoningCheckAstsRequest request) throws Exception {
        if (request == null || request.premiseAsts == null || request.premiseAsts.isEmpty()
                || request.hypothesisAsts == null || request.hypothesisAsts.isEmpty()) {
            throw new IllegalArgumentException("Premise and hypothesis ASTs are required");
        }

        List<SemanticExpression> premiseExpressions = request.premiseAsts.stream()
                .map(part -> {
                    try {
                        return DrsGraphParser.parse(part);
                    } catch (Exception e) {
                        throw new IllegalArgumentException("Could not parse premise AST", e);
                    }
                }).toList();
        List<SemanticExpression> hypothesisExpressions = request.hypothesisAsts.stream()
                .map(part -> {
                    try {
                        return DrsGraphParser.parse(part);
                    } catch (Exception e) {
                        throw new IllegalArgumentException("Could not parse hypothesis AST", e);
                    }
                }).toList();

        SemanticExpression premiseExpression = DrsSequenceMerger.merge(premiseExpressions).resolveMerges();
        SemanticExpression hypothesisExpression = DrsSequenceMerger.merge(hypothesisExpressions).resolveMerges();
        if (!(premiseExpression instanceof DRS premise) || !(hypothesisExpression instanceof DRS hypothesis)) {
            throw new IllegalStateException("Reasoning inputs must resolve to DRS boxes");
        }

        LinkedHashMap<String, GswbReasoningCheckAst> output = new LinkedHashMap<>();
        for (Map.Entry<ReasoningCheckType, SemanticExpression> entry :
                new DrsReasoningCheckBuilder().buildAsts(premise, hypothesis).entrySet()) {
            // Resolve only the sequence merge wrappers. Keep the resulting
            // check AST, including its operators and source indexes, for the
            // provenance-sensitive post-processing stage.
            SemanticExpression ast = entry.getValue().resolveMerges();
            output.put(entry.getKey().name().toLowerCase(),
                    new GswbReasoningCheckAst(ast.toString(), ast.toJson()));
        }
        return new GswbReasoningCheckAstsOutput(output);
    }

    @CrossOrigin
    @GetMapping(value = "/gswb_batch_session/{sessionKey}", produces = "application/json")
    public GswbBatchOutput getBatchSession(@org.springframework.web.bind.annotation.PathVariable String sessionKey) {
        return gswbRedisSessionService.loadBatchOutput(sessionKey);
    }

    @CrossOrigin
    @org.springframework.web.bind.annotation.DeleteMapping(value = "/gswb_batch_session/{sessionKey}", produces = "application/json")
    public HashMap<String, String> deleteBatchSession(@org.springframework.web.bind.annotation.PathVariable String sessionKey) {
        gswbRedisSessionService.clear(sessionKey);
        HashMap<String, String> response = new HashMap<>();
        response.put("status", "ok");
        return response;
    }

    // --------------------------
    // Parallel pipeline helpers (both endpoints call the same ones)
    // --------------------------

    private static final class RunContext {
        private final Settings settings;
        private final boolean displayDRT;
        private final boolean displayLfgxDrt;

        private RunContext(Settings settings, boolean displayDRT, boolean displayLfgxDrt) {
            this.settings = settings;
            this.displayDRT = displayDRT;
            this.displayLfgxDrt = displayLfgxDrt;
        }
    }

    private static final class LLProverAndLog {
        private final LLProver prover;
        private final StringBuilder sb;

        private LLProverAndLog(LLProver prover, StringBuilder sb) {
            this.prover = prover;
            this.sb = sb;
        }
    }

    private static final class SolutionsAndDiscriminants {
        private final List<String> solutionStrings;
        private final Map<Integer, SolutionObject> solutionIndexToObject;
        private final List<ScopeDiscriminant> finalScopeDiscriminants;

        private SolutionsAndDiscriminants(
                List<String> solutionStrings,
                Map<Integer, SolutionObject> solutionIndexToObject,
                List<ScopeDiscriminant> finalScopeDiscriminants
        ) {
            this.solutionStrings = solutionStrings;
            this.solutionIndexToObject = solutionIndexToObject;
            this.finalScopeDiscriminants = finalScopeDiscriminants;
        }
    }

    private static final class SingleRunResult {
        private final GswbOutput output;
        private final int noOfMCs;
        private final int countSolutions;

        private SingleRunResult(GswbOutput output, int noOfMCs, int countSolutions) {
            this.output = output;
            this.noOfMCs = noOfMCs;
            this.countSolutions = countSolutions;
        }
    }

    private static final class ParsedProofInputs {
        private final LexicalEntries entries;
        private final Map<Integer, GswbProofInput> origins;
        /** Per MC set: the stage graph of the parse it came from (stage labels are only unique within one parse). */
        private final Map<Integer, Graph<String, DefaultEdge>> stageGraphs;

        private ParsedProofInputs(LexicalEntries entries, Map<Integer, GswbProofInput> origins,
                                  Map<Integer, Graph<String, DefaultEdge>> stageGraphs) {
            this.entries = entries;
            this.origins = origins;
            this.stageGraphs = stageGraphs;
        }
    }

    private RunContext buildRunContext(GswbPreferences prefs) {
        boolean displayDRT = false;
        boolean displayLfgxDrt = false;
        Settings settings = new Settings();

        if (prefs.outputstyle == 4) {
            displayDRT = true;
            settings.setSemanticOutputStyle(1);
        } else if (prefs.outputstyle == Settings.LFGXDRT) {
            displayLfgxDrt = true;
            settings.setSemanticOutputStyle(Settings.LFGXDRT);
        } else {
            settings.setSemanticOutputStyle(prefs.outputstyle);
        }

        settings.setProverType(prefs.prover);
        settings.setAllowRelaxedGraph(true);
        settings.setDebugging(prefs.debugging);
        settings.setExplainFail(prefs.explainFail);
        settings.setParseSemantics(prefs.parseSem);
        settings.setNaturalDeductionOutput(prefs.naturalDeductionStyle);
        // DRS resolution requires beta reduction. Keep the effective settings
        // consistent even when a client sends an invalid combination.
        // LFGxDRT AST graphs are required by the provenance-sensitive NLI
        // post-processing path, so this mode must always expose beta-reduced
        // semantic graphs even when the UI leaves the display toggle off.
        boolean betaReduce = displayLfgxDrt || prefs.betaReduce || prefs.resolveDrs;
        settings.setBetaReduce(betaReduce);
        settings.setResolveDrs(prefs.resolveDrs);

        return new RunContext(settings, displayDRT, displayLfgxDrt);
    }

    private SingleRunResult runAndFormatSingle(
            String premiseInput,
            RunContext ctx,
            GlueParser gp,
            boolean batchMode,
            boolean includeDerivation,
            LinkedHashMap<String, Object> structure
    ) throws Exception {
        LexicalEntries mcs = gp.parseMeaningConstructorString(premiseInput);
        return runAndFormatSingle(mcs, Collections.emptyMap(), Collections.emptyMap(),
                ctx, batchMode, includeDerivation, structure);
    }

    private SingleRunResult runAndFormatSingle(
            LexicalEntries mcs,
            Map<Integer, GswbProofInput> origins,
            Map<Integer, Graph<String, DefaultEdge>> stageGraphs,
            RunContext ctx,
            boolean batchMode,
            boolean includeDerivation,
            LinkedHashMap<String, Object> structure
    ) throws Exception {

        LLProverAndLog proverAndLog = createProver(ctx.settings);
        LLProver prover = proverAndLog.prover;
        StringBuilder sb = proverAndLog.sb;

        LOGGER.fine("Running prover...");

        ProofRun run = runProofsOverLexicalEntries(mcs, prover, sb, batchMode, origins, stageGraphs, includeDerivation);

        LexicalEntries filteredMcs = filterLexicalEntriesByKeySet(mcs, run.mcSetWithSolution);
        List<McDiscriminant> finalMcDiscriminants = filteredMcs.calculateDiscriminants();

        LOGGER.fine("Formatting output...");

        SolutionsAndDiscriminants formatted =
                formatSolutionsAndDiscriminants(run.allSolutions, finalMcDiscriminants, prover.scope2instantiations,
                        prover.scope2InstantiationsByOrigin,
                        prover.scope2SourceIndexGroups, prover.scope2SourceIndexGroupsByOrigin,
                        structure, ctx.settings, origins);

        applyOptionalSemanticRendering(ctx, formatted);

        List<GswbSolution> outputSolutions = toOutputSolutions(formatted.solutionIndexToObject, ctx.displayLfgxDrt);

        List<GswbDerivation> derivations = includeDerivation ? toOutputDerivations(run, origins) : null;

        List<GswbDiscriminant> outputDiscriminants =
                toOutputDiscriminants(formatted.finalScopeDiscriminants, finalMcDiscriminants, origins);

        String log = run.log;
        if (ctx.settings.isDebugging()) {
            log = prover.db.toString() + "\n" + log;
        }

        GswbOutput output = new GswbOutput(outputSolutions, log, derivations, outputDiscriminants);
        if (outputSolutions.isEmpty() && !run.setFailures.isEmpty()) {
            // Nothing derived, and the prover said why: the views show `failure`.
            output.failure = String.join(" ", run.setFailures);
        }
        return new SingleRunResult(
                output,
                run.noOfMCs,
                run.countSolutions
        );
    }

    private ParsedProofInputs parseProofInputs(
            List<GswbProofInput> proofInputs,
            GlueParser gp
    ) throws Exception {
        LinkedHashMap<Integer, List<MeaningConstructor>> combined = new LinkedHashMap<>();
        Map<Integer, GswbProofInput> origins = new LinkedHashMap<>();
        Map<Integer, Graph<String, DefaultEdge>> stageGraphs = new HashMap<>();
        int nextKey = 1;

        for (GswbProofInput proofInput : proofInputs) {
            if (proofInput == null || proofInput.meaningConstructors == null
                    || proofInput.meaningConstructors.isBlank()) {
                continue;
            }

            InputOutputProcessor.process(proofInput.meaningConstructors);
            String translated = InputOutputProcessor.translate(proofInput.meaningConstructors);
            LexicalEntries local = gp.parseMeaningConstructorString(translated);
            for (Map.Entry<Integer, List<MeaningConstructor>> localEntry : local.lexicalEntries.entrySet()) {
                GswbProofInput origin = copyProofInput(proofInput);
                String baseMcSetId = proofInput.mcSetId == null || proofInput.mcSetId.isBlank()
                        ? proofInput.proofId : proofInput.mcSetId;
                origin.mcSetId = baseMcSetId + ":" + localEntry.getKey();
                combined.put(nextKey, localEntry.getValue());
                origins.put(nextKey, origin);
                stageGraphs.put(nextKey, local.multiStageGraph);
                nextKey++;
            }
        }

        return new ParsedProofInputs(new LexicalEntries(combined), origins, stageGraphs);
    }

    private GswbProofInput copyProofInput(GswbProofInput input) {
        GswbProofInput copy = new GswbProofInput();
        copy.proofId = input.proofId;
        copy.sentenceId = input.sentenceId;
        copy.solutionKey = input.solutionKey;
        copy.mcSetId = input.mcSetId;
        copy.meaningConstructors = input.meaningConstructors;
        copy.structure = input.structure;
        return copy;
    }

    /**
     * How one set was proved, taken right after its proof: Lev's graph analysis and Hepple's
     * charts are rebuilt for every set, so read after the loop they describe the last set only.
     * Proofs are kept per reading until the readings have their ids.
     */
    private static GswbDerivation derivationOf(LLProver prover, List<SolutionObject> solutions,
                                               IdentityHashMap<SolutionObject, String> naturalDeductionProofs,
                                               IdentityHashMap<SolutionObject, GswbProofNode> proofTrees) {
        GswbDerivation derivation = new GswbDerivation();
        for (SolutionObject solution : solutions) {
            try {
                proofTrees.put(solution, NaturalDeductionProof.getProofTree(solution.solution));
            } catch (Exception e) {
                LOGGER.log(java.util.logging.Level.WARNING, "A reading's proof could not be built", e);
            }
        }
        if (!prover.getSettings().isExplainFail()) {
            return derivation;
        }
        if (solutions.isEmpty()) {
            try {
                for (Premise premise : prover.uncombinedPremises()) {
                    derivation.partialProofTrees.add(NaturalDeductionProof.getProofTree(premise));
                }
            } catch (Exception e) {
                LOGGER.log(java.util.logging.Level.WARNING, "A set's partial proofs could not be built", e);
            }
        }
        if (prover instanceof LLProver1 lev) {
            derivation.graph = lev.analysis == null ? null : lev.analysis.returnJSONGraph();
            return derivation;
        }
        if (prover instanceof LLProver2 hepple) {
            int style = prover.getSettings().getNaturalDeductionOutput();
            for (SolutionObject solution : solutions) {
                try {
                    naturalDeductionProofs.put(solution, NaturalDeductionProof.getNaturalDeductionProof(solution.solution, style));
                } catch (Exception e) {
                    LOGGER.warning("Failed to print a natural deduction proof: " + e);
                    naturalDeductionProofs.put(solution, "The natural deduction proof could not be printed: " + oneLine(e));
                }
            }
            if (solutions.isEmpty()) {
                try {
                    derivation.explanation = failExplainer.explain(hepple.getNonAtomicChart(), hepple.getAtomicChart(), true);
                } catch (Exception e) {
                    LOGGER.warning("Failed to explain a proof without solutions: " + e);
                    derivation.explanation = "The failure could not be explained: " + oneLine(e);
                }
            }
        }
        return derivation;
    }

    /** The sets' derivations in the order of the solutions, each with its readings' ids. */
    private static List<GswbDerivation> toOutputDerivations(ProofRun run, Map<Integer, GswbProofInput> origins) {
        List<Integer> keys = new ArrayList<>(run.allSolutions.keySet());
        run.derivations.keySet().stream().filter(key -> !keys.contains(key)).forEach(keys::add);
        List<GswbDerivation> derivations = new ArrayList<>();
        for (Integer key : keys) {
            GswbDerivation derivation = run.derivations.get(key);
            if (derivation == null) {
                continue;
            }
            GswbProofInput origin = origins.get(key);
            derivation.mcSetId = origin != null && origin.mcSetId != null && !origin.mcSetId.isBlank()
                    ? origin.mcSetId : "S" + key;
            derivation.solutionKey = origin == null ? null : origin.solutionKey;
            for (SolutionObject solution : run.allSolutions.getOrDefault(key, List.of())) {
                derivation.solutionIds.add(solution.solutionId);
                String proof = run.naturalDeductionProofs.get(solution);
                if (proof != null) {
                    derivation.proofs.put(solution.solutionId, proof);
                }
                GswbProofNode tree = run.proofTrees.get(solution);
                if (tree != null) {
                    derivation.proofTrees.put(solution.solutionId, tree);
                }
            }
            derivations.add(derivation);
        }
        return derivations;
    }

    private static final class ProofRun {
        private final LinkedHashMap<Integer, List<SolutionObject>> allSolutions;
        private final HashSet<Integer> mcSetWithSolution;
        private final int noOfMCs;
        private final int countSolutions;
        private final String log;
        /** Only when derivations are sent: by set, and the proofs by reading. */
        private final LinkedHashMap<Integer, GswbDerivation> derivations;
        private final IdentityHashMap<SolutionObject, String> naturalDeductionProofs;
        private final IdentityHashMap<SolutionObject, GswbProofNode> proofTrees;
        /** Why sets have no readings when the prover said so (refused or failed), distinct. */
        private final LinkedHashSet<String> setFailures;

        private ProofRun(
                LinkedHashMap<Integer, List<SolutionObject>> allSolutions,
                HashSet<Integer> mcSetWithSolution,
                int noOfMCs,
                int countSolutions,
                String log,
                LinkedHashMap<Integer, GswbDerivation> derivations,
                IdentityHashMap<SolutionObject, String> naturalDeductionProofs,
                IdentityHashMap<SolutionObject, GswbProofNode> proofTrees,
                LinkedHashSet<String> setFailures
        ) {
            this.setFailures = setFailures;
            this.derivations = derivations;
            this.naturalDeductionProofs = naturalDeductionProofs;
            this.proofTrees = proofTrees;
            this.allSolutions = allSolutions;
            this.mcSetWithSolution = mcSetWithSolution;
            this.noOfMCs = noOfMCs;
            this.countSolutions = countSolutions;
            this.log = log;
        }
    }

    private ProofRun runProofsOverLexicalEntries(
            LexicalEntries mcs,
            LLProver prover,
            StringBuilder sb,
            boolean batchMode,
            Map<Integer, GswbProofInput> origins,
            Map<Integer, Graph<String, DefaultEdge>> stageGraphs,
            boolean includeDerivation
    ) {
        int noOfMCs = 0;
        LinkedHashMap<Integer, GswbDerivation> derivations = new LinkedHashMap<>();
        IdentityHashMap<SolutionObject, String> naturalDeductionProofs = new IdentityHashMap<>();
        IdentityHashMap<SolutionObject, GswbProofNode> proofTrees = new IdentityHashMap<>();
        LinkedHashSet<String> setFailures = new LinkedHashSet<>();
        int countSolutions = 0;

        LinkedHashMap<Integer, List<SolutionObject>> allSolutions = new LinkedHashMap<>();
        HashSet<Integer> mcSetWithSolution = new HashSet<>();

        prover.scope2SourceIndexGroupsByOrigin.clear();
        prover.scope2InstantiationsByOrigin.clear();

        String log = "";

        for (Integer key : mcs.lexicalEntries.keySet()) {
            try {
                GswbProofInput origin = origins.get(key);
                prover.currentProofOrigin = origin == null ? null : originTag(origin);
                // Repacked proof inputs: give the prover the stage graph of this set's own parse.
                Graph<String, DefaultEdge> stageGraph = stageGraphs.get(key);
                if (stageGraph != null) {
                    mcs.multiStageGraph = stageGraph;
                }
                noOfMCs += mcs.lexicalEntries.get(key).size();

                if (prover instanceof LLProver1 lev) {
                    lev.analysis = null;
                }
                List<SolutionObject> solutions = prover.searchProof(key, mcs);
                allSolutions.put(key, solutions);
                if (includeDerivation) {
                    derivations.put(key, derivationOf(prover, solutions, naturalDeductionProofs, proofTrees));
                }

                if (!solutions.isEmpty()) {
                    mcSetWithSolution.add(key);
                }

                countSolutions += solutions.size();

                if (!batchMode) {
                    log = log + "#### Proof with index " + key + " ####\n";
                    log = log + sb.toString() + "\n";
                }

                sb.setLength(0);
                prover.currentProofOrigin = null;

            } catch (UnsupportedGlueException e) {
                // The set has no readings, and why is known: no stack trace.
                LOGGER.warning("MC set " + key + " refused: " + e.getMessage());
                setFailures.add(e.getMessage());
                if (includeDerivation) {
                    GswbDerivation refused = new GswbDerivation();
                    refused.explanation = e.getMessage();
                    derivations.put(key, refused);
                }
                sb.setLength(0);
                prover.currentProofOrigin = null;
            } catch (LexVariableHandler.VariablePoolExhaustedException e) {
                // Not this MC set's problem: every later set would lose readings too.
                throw e;
            } catch (Exception e) {
                LOGGER.log(java.util.logging.Level.WARNING, "MC set " + key + ": the prover failed", e);
                String failure = "The prover failed: " + oneLine(e);
                setFailures.add(failure);
                if (includeDerivation) {
                    GswbDerivation failed = new GswbDerivation();
                    failed.explanation = failure;
                    derivations.put(key, failed);
                }
                sb.setLength(0);
                prover.currentProofOrigin = null;
            }
        }
        return new ProofRun(orderMcSetsByViolations(allSolutions, origins), mcSetWithSolution, noOfMCs,
                countSolutions, log, derivations, naturalDeductionProofs, proofTrees, setFailures);
    }

    /** The prover orders readings within one MC set; this orders a sentence's MC sets among
     *  themselves, by their best reading (fewest insitu, then fewest surface-order violations),
     *  so the most surface-faithful reading leads. Sets stay whole -- readings are never
     *  interleaved across sets -- and the sort is stable. Each sentence's sets keep the slots
     *  they had in the request, so sentences are not reordered against each other. */
    public static LinkedHashMap<Integer, List<SolutionObject>> orderMcSetsByViolations(
            LinkedHashMap<Integer, List<SolutionObject>> allSolutions,
            Map<Integer, GswbProofInput> origins) {
        List<Integer> keys = new ArrayList<>(allSolutions.keySet());
        Map<String, List<Integer>> slotsBySentence = new LinkedHashMap<>();
        for (int slot = 0; slot < keys.size(); slot++) {
            GswbProofInput origin = origins == null ? null : origins.get(keys.get(slot));
            String sentence = origin == null ? null : origin.sentenceId;
            slotsBySentence.computeIfAbsent(sentence, ignored -> new ArrayList<>()).add(slot);
        }
        // A set's best reading is its first: the prover already sorted within the set. Sets
        // without a reading go last.
        Comparator<Integer> byBestReading = Comparator
                .comparingInt((Integer key) -> allSolutions.get(key).isEmpty()
                        ? Integer.MAX_VALUE : allSolutions.get(key).get(0).insituViolations)
                .thenComparingInt(key -> allSolutions.get(key).isEmpty()
                        ? Integer.MAX_VALUE : allSolutions.get(key).get(0).surfaceOrderViolations);
        Integer[] ordered = new Integer[keys.size()];
        for (List<Integer> slots : slotsBySentence.values()) {
            List<Integer> sentenceKeys = new ArrayList<>();
            for (Integer slot : slots) {
                sentenceKeys.add(keys.get(slot));
            }
            sentenceKeys.sort(byBestReading);
            for (int i = 0; i < slots.size(); i++) {
                ordered[slots.get(i)] = sentenceKeys.get(i);
            }
        }
        LinkedHashMap<Integer, List<SolutionObject>> result = new LinkedHashMap<>();
        for (Integer key : ordered) {
            result.put(key, allSolutions.get(key));
        }
        return result;
    }

    private void applyOptionalSemanticRendering(RunContext ctx, SolutionsAndDiscriminants formatted) throws Exception {
        if ((!ctx.displayDRT && !ctx.displayLfgxDrt) || formatted.solutionStrings.isEmpty()) {
            return;
        }
        if (ctx.displayLfgxDrt) {
            for (Integer idx : formatted.solutionIndexToObject.keySet().stream().sorted().toList()) {
                SolutionObject so = formatted.solutionIndexToObject.get(idx);
                if (!(so.solution.getSemTerm() instanceof glueSemantics.semantics.LfgxDrtSemanticRepresentation)) {
                    throw new RuntimeException("Expected LFGxDRT semantic payload for solution " + idx);
                }
                glueSemantics.semantics.LfgxDrtSemanticRepresentation wrapped =
                        (glueSemantics.semantics.LfgxDrtSemanticRepresentation) so.solution.getSemTerm();
                SemanticExpression sol = wrapped.getDelegate();
                String assembledSolution = sol.toString();
                LOGGER.fine("Assembled LFGxDRT solution " + idx + ": " + assembledSolution);
                if (ctx.settings.isBetaReduce()) {
                    sol = sol.betaReduce();
                }
                if (ctx.settings.isResolveDrs()) {
                    sol = sol.resolveMerges();
                }

                sol.setSourceIndex(so.sourceIndex);
                // Source provenance belongs to graph JSON; keep the public semantic text clean.
                so.semantic = sol.toString();

                // Keep display text/SVG independent from the graph payload.
                // The graph must remain available for source provenance even
                // when the display preference leaves DRS merges unresolved.
                so.graph = semanticGraphFor(sol);
                if (so.graph == null) {
                    LOGGER.warning("Could not render provenance graph for solution " + idx);
                }

                try {
                    so.solutionString = new DrsSvgRenderer().toSvg(sol);
                } catch (Exception e) {
                    throw new RuntimeException("Failed to render SVG for solution " + idx, e);
                }
            }
            return;
        }

        List<String> rendered = PrintDRT.printDRT(formatted.solutionStrings, ctx.settings.isResolveDrs())
                .stream()
                .flatMap(s -> Arrays.stream(s.split("####")))
                .map(String::trim)
                .filter(part -> !part.isEmpty())
                .collect(Collectors.toList());

        // One DRS per solution, or none at all: keeping the unrendered solution terms made a
        // reading of a `solution(N, app(...))` term nothing downstream can read.
        if (rendered.size() != formatted.solutionIndexToObject.size()) {
            throw new IllegalStateException("Prolog rendered " + rendered.size() + " DRS(s) for "
                    + formatted.solutionIndexToObject.size() + " solution(s)");
        }
        for (Integer idx : formatted.solutionIndexToObject.keySet().stream().sorted().toList()) {
            formatted.solutionIndexToObject.get(idx).solutionString = rendered.get(idx);
        }
    }

    private List<GswbSolution> toOutputSolutions(Map<Integer, SolutionObject> solutionsByIndex, boolean isLfgxdrt) {
        List<GswbSolution> outputSolutions = new ArrayList<>();
        for (Integer idx : solutionsByIndex.keySet().stream().sorted().toList()) {
            SolutionObject so = solutionsByIndex.get(idx);
            GswbSolution output = new GswbSolution();
            output.id = so.solutionId;
            output.sourceIndex = so.sourceIndex;
            output.proofId = so.proofId;
            output.solutionKey = so.solutionKey;
            output.mcSetId = so.mcSetId;
            output.insituViolations = so.insituViolations;
            output.surfaceOrderViolations = so.surfaceOrderViolations;
            // The reading is sent once, as its semanticAnalysis. solutionString is SVG only in
            // LFGxDRT display mode (applyOptionalSemanticRendering); otherwise it is the
            // reading as text (prolog-drt or a plain output style).
            output.semanticAnalysis = new GswbSemanticAnalysis(
                    so.solutionKey,
                    so.solutionId == null ? "semantic" : so.solutionId,
                    so.semantic,
                    null,
                    so.graph,
                    isLfgxdrt ? SemanticModel.LFGXDRT.value() : SemanticModel.PROLOG_DRT.value(),
                    isLfgxdrt ? so.solutionString : null);
            if (!isLfgxdrt) {
                output.semanticAnalysis.prologRender = so.solutionString;
            }
            if (so.solutionKey != null && !so.solutionKey.isBlank()) {
                output.synSemMapping.put(so.solutionKey, List.of(output.id));
            }
            outputSolutions.add(output);
        }
        return outputSolutions;
    }

    /**
     * The graph post-processing reads: the resolved DRS, whatever the display shows (I5) -- so
     * its state and referent names are the labels the PCDRS will print. Resolving folds merges
     * of boxes without referents, which renumbers, so an unresolved graph would name states the
     * PCDRS does not have. Built from a copy: resolving must not renumber the referents the
     * display still prints (I8).
     */
    private LinkedHashMap<String, Object> semanticGraphFor(SemanticExpression expression) {
        try {
            SemanticExpression copy;
            try {
                copy = de.ukon.lfgxdrt.DrsAstCopier.copyStructure(expression);
            } catch (IllegalArgumentException lambdaTerm) {
                // Not beta-reduced yet (a display preference): reduce, then copy.
                copy = de.ukon.lfgxdrt.DrsAstCopier.copyStructure(expression.betaReduce());
            }
            return copy.resolveMerges().toJson();
        } catch (Exception e) {
            LOGGER.warning("Could not derive a provenance graph: " + e.getMessage());
            return null;
        }
    }

    private boolean hasCanonicalGraph(LinkedHashMap<String, Object> structure) {
        return structure != null && structure.get("nodes") instanceof List<?>
                && structure.get("edges") instanceof List<?>;
    }

    private LinkedHashMap<String, String> extractNodeNames(Map<String, Object> structure) {
        LinkedHashMap<String, String> nodeNames = new LinkedHashMap<>();
        Object nodes = structure == null ? null : structure.get("nodes");
        if (nodes instanceof Iterable<?> nodeList) {
            for (Object node : nodeList) {
                if (!(node instanceof Map<?, ?> nodeMap) || nodeMap.get("id") == null) {
                    continue;
                }
                if (nodeMap.get("avp") instanceof Map<?, ?> avp && avp.get("NAME") != null) {
                    nodeNames.put(String.valueOf(nodeMap.get("id")).trim(),
                            String.valueOf(avp.get("NAME")).trim());
                }
            }
        }
        forEachFact(structure, "NAME", nodeNames::put);
        // A referent is named with the state that introduces it, as A: writes it (s4:x2):
        // sibling branches reuse names (I3).
        Map<String, String> plain = new HashMap<>(nodeNames);
        forEachFact(structure, "IN", (state, referent) -> {
            if (plain.get(state) != null && plain.get(referent) != null) {
                nodeNames.put(referent, plain.get(state) + ":" + plain.get(referent));
            }
        });
        return nodeNames;
    }

    /** Marks the node a rule makes a pronoun's antecedent when it may stay unbound
     *  ({@code #a POSSIBLE-ANT #u & #u UNBOUND true}): a node, as a value would overwrite the
     *  pronoun's other antecedents (LiGER attributes take one value), one per pronoun. */
    private static final String UNBOUND = "UNBOUND";

    private LinkedHashMap<String, LinkedHashSet<String>> extractFacts(
            Map<String, Object> structure, Map<String, String> nodeNames, String relation) {
        Set<String> unbound = new HashSet<>();
        forEachFact(structure, UNBOUND, (sourceId, targetId) -> unbound.add(sourceId));
        LinkedHashMap<String, LinkedHashSet<String>> candidates = new LinkedHashMap<>();
        collectFacts(structure, nodeNames, unbound, relation, candidates);
        return candidates;
    }

    /** By the NAMEs of source and target; a target marked {@link #UNBOUND} is the antecedent "/". */
    private void collectFacts(Object value,
                              Map<String, String> nodeNames,
                              Set<String> unbound,
                              String wanted,
                              LinkedHashMap<String, LinkedHashSet<String>> candidates) {
        forEachFact(value, wanted, (sourceId, targetId) -> {
            String sourceName = nodeNames.get(sourceId);
            String targetName = unbound.contains(targetId) ? "/" : nodeNames.get(targetId);
            if (sourceName == null || targetName == null) {
                LOGGER.warning("Ignoring " + wanted + " without NAME features: source="
                        + sourceId + ", target=" + targetId);
            } else if (!sourceName.isEmpty() && !targetName.isEmpty()) {
                candidates.computeIfAbsent(sourceName, ignored -> new LinkedHashSet<>()).add(targetName);
            }
        });
    }

    /** Every {@code wanted} fact of a structure, source id and target id. */
    private void forEachFact(Object value, String wanted, java.util.function.BiConsumer<String, String> action) {
        if (value instanceof Map<?, ?> map) {
            Object relation = map.get("relationLabel");
            Object source = map.containsKey("fsNode") ? map.get("fsNode") : map.get("sourceNode");
            Object target = map.containsKey("fsValue") ? map.get("fsValue") : map.get("targetNode");
            if (wanted.equals(String.valueOf(relation)) && source != null && target != null) {
                action.accept(String.valueOf(source).trim(), String.valueOf(target).trim());
            }
            for (Object child : map.values()) {
                forEachFact(child, wanted, action);
            }
        } else if (value instanceof Iterable<?> iterable) {
            for (Object child : iterable) {
                forEachFact(child, wanted, action);
            }
        }
    }

    private List<LinkedHashMap<String, String>> expandAnaphoraMappings(
            LinkedHashMap<String, LinkedHashSet<String>> candidates) {
        List<LinkedHashMap<String, String>> results = new ArrayList<>();
        results.add(new LinkedHashMap<>());
        for (Map.Entry<String, LinkedHashSet<String>> entry : candidates.entrySet()) {
            List<LinkedHashMap<String, String>> next = new ArrayList<>();
            for (LinkedHashMap<String, String> partial : results) {
                for (String antecedent : entry.getValue()) {
                    LinkedHashMap<String, String> expanded = new LinkedHashMap<>(partial);
                    expanded.put(entry.getKey(), antecedent);
                    next.add(expanded);
                }
            }
            results = next;
        }
        return results;
    }

    private AnaphoraMapping toAnaphoraMapping(Map<String, String> mapping) {
        AnaphoraMapping result = new AnaphoraMapping();
        for (Map.Entry<String, String> entry : mapping.entrySet()) {
            result.addRelation(new AnaphoraRelation(
                    new DiscourseReferent(entry.getKey()), entry.getValue()));
        }
        return result;
    }

    private LLProverAndLog createProver(Settings settings) {
        StringBuilder sb = new StringBuilder();
        return new LLProverAndLog(LLProver.forSettings(settings, sb), sb);
    }

    private List<String> sortedBatchKeys(Set<String> ids) {
        List<String> keys = new ArrayList<>(ids);
        keys.sort(Comparator.comparingInt(s -> Integer.parseInt(s.replaceAll("\\D", ""))));
        return keys;
    }

    private LexicalEntries filterLexicalEntriesByKeySet(LexicalEntries mcs, Set<Integer> keysToKeep) {
        LinkedHashMap<Integer, List<MeaningConstructor>> filtered = new LinkedHashMap<>();
        for (Integer key : mcs.lexicalEntries.keySet()) {
            if (keysToKeep.contains(key)) {
                filtered.put(key, mcs.lexicalEntries.get(key));
            }
        }
        return new LexicalEntries(filtered);
    }

    private SolutionsAndDiscriminants formatSolutionsAndDiscriminants(
            LinkedHashMap<Integer, List<SolutionObject>> allSolutions,
            List<McDiscriminant> finalMcDiscriminants,
            LinkedHashMap<String, LinkedHashSet<String>> scope2instantiations,
            LinkedHashMap<String, LinkedHashMap<String, LinkedHashSet<String>>> scope2InstantiationsByOrigin,
            LinkedHashMap<String, List<LinkedHashSet<Integer>>> scope2SourceIndexGroups,
            LinkedHashMap<String, LinkedHashMap<String, List<LinkedHashSet<Integer>>>> scope2SourceIndexGroupsByOrigin,
            LinkedHashMap<String, Object> structure,
            Settings settings,
            Map<Integer, GswbProofInput> origins
    ) {
        Map<Integer, SolutionObject> solutionIndexToObject = new HashMap<>();
        List<String> solutions = new ArrayList<>();

        HashMap<String, ScopeDiscriminant> scopeDiscriminants = new HashMap<>();

        int solutionIndex = 0;
        int scopeDiscriminantIndex = 0;

        for (Integer key : allSolutions.keySet()) {
            for (int i = 0; i < allSolutions.get(key).size(); i++) {

                SolutionObject currentSO = allSolutions.get(key).get(i);
                GswbProofInput origin = origins.get(key);
                if (origin != null) {
                    currentSO.proofId = origin.proofId;
                    currentSO.solutionKey = origin.solutionKey;
                    currentSO.mcSetId = origin.mcSetId;
                    currentSO.sentenceId = origin.sentenceId;
                }

                String currentSolution = buildSolutionString(settings, key, i, currentSO).trim();

                String idPrefix = origin != null && origin.sentenceId != null && !origin.sentenceId.isBlank()
                        ? origin.sentenceId
                        : origin != null && origin.solutionKey != null && !origin.solutionKey.isBlank()
                        ? origin.solutionKey
                        : null;
                String currentSolutionId = idPrefix != null ? idPrefix + "-s" + solutionIndex : "s" + solutionIndex;

                for (McDiscriminant d : finalMcDiscriminants) {
                    if (d.mcSetIds.contains(key)) {
                        d.associatedSolutions.add(currentSolutionId);
                    }
                }

                for (String sd : currentSO.scopeDiscriminants) {
                    ScopeDiscriminant existing = scopeDiscriminants.get(sd);
                    if (existing == null) {
                        LinkedHashSet<String> instantiations = instantiationsFor(sd, origin,
                                scope2instantiations, scope2InstantiationsByOrigin);
                        ScopeDiscriminant newSD =
                        new ScopeDiscriminant("sc" + scopeDiscriminantIndex, sd, new HashSet<>(), instantiations);
                        newSD.solutionIds.add(currentSolutionId);
                        addOrigin(newSD, origin);
                        scopeDiscriminants.put(sd, newSD);
                        scopeDiscriminantIndex++;
                    } else {
                        existing.solutionIds.add(currentSolutionId);
                        addOrigin(existing, origin);
                        existing.instantiations.addAll(instantiationsFor(sd, origin,
                                scope2instantiations, scope2InstantiationsByOrigin));
                    }
                }

                currentSO.solutionString = currentSolution;
                currentSO.solutionId = currentSolutionId;

                solutions.add(currentSolution);
                solutionIndexToObject.put(solutionIndex, currentSO);
                solutionIndex++;
            }
        }

        List<ScopeDiscriminant> finalScopeDiscriminants =
                finalizeScopeDiscriminants(scopeDiscriminants, solutions.size());
        reconcileDiscriminantOrigins(finalScopeDiscriminants, solutionIndexToObject,
                scope2InstantiationsByOrigin, !origins.isEmpty());

        enrichScopeSurfaceLabels(finalScopeDiscriminants, scope2SourceIndexGroups,
                        scope2SourceIndexGroupsByOrigin, structure, origins);
        setScopeSurfaceKeys(finalScopeDiscriminants, scope2SourceIndexGroups, scope2SourceIndexGroupsByOrigin);

        return new SolutionsAndDiscriminants(solutions, solutionIndexToObject, finalScopeDiscriminants);
    }

    private void reconcileDiscriminantOrigins(
            List<ScopeDiscriminant> discriminants,
            Map<Integer, SolutionObject> solutionsByIndex,
            LinkedHashMap<String, LinkedHashMap<String, LinkedHashSet<String>>> instantiationsByOrigin,
            boolean hasStructuredOrigins
    ) {
        if (!hasStructuredOrigins) {
            return;
        }
        for (ScopeDiscriminant discriminant : discriminants) {
            discriminant.originIds.clear();
            discriminant.instantiations.clear();
            for (String solutionId : discriminant.solutionIds) {
                SolutionObject solution = solutionsByIndex.values().stream()
                        .filter(candidate -> solutionId.equals(candidate.solutionId))
                        .findFirst()
                        .orElse(null);
                String originId = solution == null
                        ? null
                        : (solution.mcSetId == null || solution.mcSetId.isBlank()
                        ? solution.proofId : solution.mcSetId);
                if (originId == null || originId.isBlank()) {
                    continue;
                }
                discriminant.originIds.add(originId);
                LinkedHashMap<String, LinkedHashSet<String>> values = instantiationsByOrigin.get(originId);
                if (values != null) {
                    discriminant.instantiations.addAll(values.getOrDefault(
                            discriminant.scopeConstraint, new LinkedHashSet<>()));
                }
            }
        }
    }

    private LinkedHashSet<String> instantiationsFor(
            String scope,
            GswbProofInput origin,
            LinkedHashMap<String, LinkedHashSet<String>> allInstantiations,
            LinkedHashMap<String, LinkedHashMap<String, LinkedHashSet<String>>> instantiationsByOrigin
    ) {
        String originId = originTag(origin);
        if (originId != null) {
            LinkedHashMap<String, LinkedHashSet<String>> originValues = instantiationsByOrigin.get(originId);
            if (originValues != null && originValues.containsKey(scope)) {
                return new LinkedHashSet<>(originValues.get(scope));
            }
        }
        return new LinkedHashSet<>(allInstantiations.getOrDefault(scope, new LinkedHashSet<>()));
    }

    private void enrichScopeSurfaceLabels(List<ScopeDiscriminant> discriminants,
                                          LinkedHashMap<String, List<LinkedHashSet<Integer>>> groupsByScope,
                                          LinkedHashMap<String, LinkedHashMap<String, List<LinkedHashSet<Integer>>>> groupsByOrigin,
                                          LinkedHashMap<String, Object> structure,
                                          Map<Integer, GswbProofInput> origins) {
        if (discriminants.isEmpty()) {
            return;
        }

        for (ScopeDiscriminant discriminant : discriminants) {
            boolean hasGlobalGroups = groupsByScope.containsKey(discriminant.scopeConstraint);
            boolean hasOriginGroups = groupsByOrigin.values().stream()
                    .anyMatch(groups -> groups.containsKey(discriminant.scopeConstraint));
            if (!hasGlobalGroups && !hasOriginGroups) {
                continue;
            }
            if (discriminant.originIds.isEmpty()) {
                List<LinkedHashSet<Integer>> sourceGroups = groupsByScope.get(discriminant.scopeConstraint);
                if (sourceGroups == null) {
                    sourceGroups = groupsByOrigin.values().stream()
                            .map(groups -> groups.get(discriminant.scopeConstraint))
                            .filter(Objects::nonNull)
                            .findFirst()
                            .orElse(null);
                }
                String label = resolveSurfaceLabel(discriminant, sourceGroups, structure);
                if (label != null) {
                    discriminant.surfaceLabel = label;
                }
                continue;
            }
            for (String originId : discriminant.originIds) {
                LinkedHashMap<String, List<LinkedHashSet<Integer>>> originGroups = groupsByOrigin.get(originId);
                List<LinkedHashSet<Integer>> sourceGroups = originGroups == null
                        ? groupsByScope.get(discriminant.scopeConstraint)
                        : originGroups.get(discriminant.scopeConstraint);
                LinkedHashMap<String, Object> originStructure = origins.values().stream()
                        .filter(origin -> originId.equals(originTag(origin)))
                        .map(origin -> origin.structure)
                        .filter(Objects::nonNull)
                        .findFirst()
                        .orElse(null);
                String label = resolveSurfaceLabel(discriminant, sourceGroups, originStructure);
                if (label != null) {
                    discriminant.surfaceLabelsByOrigin.put(originId, label);
                    if (discriminant.surfaceLabel == null) {
                        discriminant.surfaceLabel = label;
                    }
                }
            }
        }
    }

    /** Where each scope discriminant's two elements start in the sentence -- outscoping first --
     *  so a view can list the scopings that follow the surface order first. */
    private void setScopeSurfaceKeys(List<ScopeDiscriminant> discriminants,
                                     LinkedHashMap<String, List<LinkedHashSet<Integer>>> groupsByScope,
                                     LinkedHashMap<String, LinkedHashMap<String, List<LinkedHashSet<Integer>>>> groupsByOrigin) {
        for (ScopeDiscriminant discriminant : discriminants) {
            List<LinkedHashSet<Integer>> groups = groupsByScope.get(discriminant.scopeConstraint);
            if (groups == null) {
                groups = groupsByOrigin.values().stream()
                        .map(byScope -> byScope.get(discriminant.scopeConstraint))
                        .filter(Objects::nonNull)
                        .findFirst()
                        .orElse(null);
            }
            if (groups == null || groups.size() < 2) {
                continue;
            }
            discriminant.surfaceKey = Arrays.asList(
                    groups.get(0).stream().min(Integer::compareTo).orElse(null),
                    groups.get(1).stream().min(Integer::compareTo).orElse(null));
        }
    }

    private String resolveSurfaceLabel(ScopeDiscriminant discriminant,
                                       List<LinkedHashSet<Integer>> sourceGroups,
                                       LinkedHashMap<String, Object> structure) {
        if (structure == null || sourceGroups == null || sourceGroups.isEmpty()) {
            return null;
        }
        try {
            Map<String, Object> request = new LinkedHashMap<>();
            request.put("structure", structure);
            request.put("sourceIndexGroups", sourceGroups.stream().map(ArrayList::new).toList());
            Map<?, ?> response = restTemplate.postForObject(ligerApiUrl + "/resolve_source_spans", request, Map.class);
            List<?> spans = response == null || !(response.get("spans") instanceof List<?> values)
                    ? List.of() : values;
            List<String> parts = new ArrayList<>();
            for (Object spanValue : spans) {
                if (spanValue instanceof Map<?, ?> span) {
                    Object rawText = span.get("text");
                    String text = rawText == null ? "" : String.valueOf(rawText).trim();
                    Object start = span.get("start");
                    Object end = span.get("end");
                    if (!text.isEmpty()) {
                        parts.add(text + (start != null && end != null ? "[" + start + "-" + end + "]" : ""));
                    }
                }
            }
            return parts.isEmpty() ? null : String.join(" > ", parts);
        } catch (Exception e) {
            LOGGER.warning("Could not resolve scope discriminant surface label for "
                    + discriminant.discriminantID + ": " + e.getMessage());
            return null;
        }
    }

    private String buildSolutionString(Settings settings, Integer key, int i, SolutionObject so) {
        StringBuilder solutionBuilder = new StringBuilder();
        if (settings.getSemanticOutputStyle() == Settings.LFGXDRT) {
            solutionBuilder.append(so.solution.getSemTerm().toString());
        } else if (settings.getSemanticOutputStyle() == 1) {
            solutionBuilder.append("solution").append("(").append(key).append(i).append(",");
            solutionBuilder.append(so.solution.getSemTerm().toString());
            solutionBuilder.append(").");
        } else if (settings.getSemanticOutputStyle() == 0) {
            solutionBuilder.append(key).append(i).append(": ").append(so.solution.getSemTerm().toString());
        }
        return solutionBuilder.toString();
    }

    private List<ScopeDiscriminant> finalizeScopeDiscriminants(
            Map<String, ScopeDiscriminant> scopeDiscriminants,
            int solutionSize
    ) {
        scopeDiscriminants.entrySet().removeIf(e -> e.getValue().solutionIds.size() == solutionSize);

        List<ScopeDiscriminant> initial = scopeDiscriminants.values().stream()
                .sorted(Comparator.comparingDouble((ScopeDiscriminant v) ->
                        entropy(v.solutionIds.size(), solutionSize)))
                .toList();

        Map<Set<String>, ScopeDiscriminant> unique = new LinkedHashMap<>();
        for (ScopeDiscriminant d : initial) {
            Set<String> key = Set.copyOf(d.solutionIds);
            unique.putIfAbsent(key, d);
        }

        List<ScopeDiscriminant> finals = new ArrayList<>(unique.values());
        Collections.reverse(finals);
        return finals;
    }

    private List<GswbDiscriminant> toOutputDiscriminants(
            List<ScopeDiscriminant> scopeDiscriminants,
            List<McDiscriminant> mcDiscriminants,
            Map<Integer, GswbProofInput> origins
    ) {
        List<GswbDiscriminant> out = new ArrayList<>();
        for (ScopeDiscriminant d : scopeDiscriminants) {
            GswbDiscriminant output = new GswbDiscriminant(d.discriminantID, "scope", d.scopeConstraint,
                    d.solutionIds, d.instantiations, d.surfaceLabel);
            output.originIds = d.originIds;
            output.surfaceLabelsByOrigin = d.surfaceLabelsByOrigin;
            output.surfaceKey = d.surfaceKey;
            if (d.surfaceKey != null && d.surfaceKey.get(0) != null && d.surfaceKey.get(1) != null) {
                output.surfaceAligned = d.surfaceKey.get(0) < d.surfaceKey.get(1);
            }
            out.add(output);
        }
        for (McDiscriminant mc : mcDiscriminants) {
            GswbDiscriminant output = new GswbDiscriminant(mc.discriminantID, "MCs", mc.meaningConstructor,
                    mc.associatedSolutions);
            for (Integer mcSetId : mc.mcSetIds) {
                GswbProofInput origin = origins.get(mcSetId);
                String originId = originTag(origin);
                if (originId != null) {
                    mc.originIds.add(originId);
                }
            }
            output.originIds = mc.originIds;
            out.add(output);
        }
        return out;
    }

    private void addOrigin(ScopeDiscriminant discriminant, GswbProofInput origin) {
        String originId = originTag(origin);
        if (originId == null || originId.isBlank()) {
            return;
        }
        discriminant.originIds.add(originId);
    }

    private String originTag(GswbProofInput origin) {
        if (origin == null) {
            return null;
        }
        return origin.mcSetId == null || origin.mcSetId.isBlank()
                ? origin.proofId
                : origin.mcSetId;
    }

    private static double entropy(int k, int n) {
        if (n <= 0) return 0.0;
        if (k <= 0 || k >= n) return 0.0;
        double p = (double) k / (double) n;
        return -(p * log2(p) + (1.0 - p) * log2(1.0 - p));
    }

    private static double log2(double x) {
        return Math.log(x) / Math.log(2.0);
    }
}
