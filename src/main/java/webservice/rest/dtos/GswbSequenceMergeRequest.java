package webservice.rest.dtos;

import java.util.ArrayList;
import java.util.List;

public class GswbSequenceMergeRequest {
    /** Ordered semantic parents. Syntax structures are merged by LiGER separately. */
    public List<GswbSemanticMergePart> parts = new ArrayList<>();

    public String solutionKey;
    public String mcSetId;
    public boolean resolveDrs = true;

    public GswbSequenceMergeRequest() {
    }
}
