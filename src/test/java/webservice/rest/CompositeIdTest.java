package webservice.rest;

import org.junit.jupiter.api.Test;

import java.util.Arrays;
import java.util.List;

import static org.junit.jupiter.api.Assertions.*;

/**
 * A merged reading's ids are its parts' ids joined by '+', in order, as the client builds them.
 * A part without one is an error: its semantic id used to fall back to the part's solutionId,
 * and its syntax id to its semantic id, so a syntax id could name a semantic reading (clean-up D5).
 */
class CompositeIdTest {

    @Test
    void joinsThePartsInOrder() {
        assertEquals("S0-s1+S1-s0", GswbController.compositeId(List.of("S0-s1", "S1-s0"), "id"));
    }

    @Test
    void aPartWithoutAnIdIsAnError() {
        for (String blank : Arrays.asList(null, "", "  ")) {
            IllegalArgumentException error = assertThrows(IllegalArgumentException.class,
                    () -> GswbController.compositeId(Arrays.asList("S0", blank), "syntacticOrigin"));
            assertTrue(error.getMessage().contains("part 2") && error.getMessage().contains("syntacticOrigin"),
                    error.getMessage());
        }
    }
}
