package webservice.rest.dtos;

import java.util.Map;

/** /health's answer, in the shape every XLE+Glue service uses (xleplusglue Redis/service_info.py). */
public class GswbHealth {

    /** "ok", or "incomplete" when something in {@link #needs} was not found. */
    public String status;
    public String version;
    /** What GSWB needs on this machine, and whether it was found. */
    public Map<String, Boolean> needs;
    /** What is missing and what that means; null when nothing is. */
    public String message;
}
