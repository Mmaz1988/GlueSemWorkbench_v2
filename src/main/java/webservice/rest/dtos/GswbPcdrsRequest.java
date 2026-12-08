package webservice.rest.dtos;

import java.util.LinkedHashMap;

public class GswbPcdrsRequest {
    public String semantic;
    public String parentSolutionId;
    public LinkedHashMap<String, Object> mergedStructure;
    // Whether the post-processing rules ran over mergedStructure (required): with rules, the
    // readings are what the rules propose; without, the one default reading.
    public Boolean rulesApplied;
    // Whether to render each reading to SVG (`solution`) (required): true where the readings are
    // shown, false where they are only combined further; a reading's SVG can be rendered later
    // from its `semantic` (/render_pcdrs).
    public Boolean includeSvg;

    public GswbPcdrsRequest() {
    }
}
