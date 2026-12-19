package com.shaft.commandline.mcp;

import com.shaft.commandline.session.LaunchSpec;
import org.junit.jupiter.api.Test;

import java.util.ArrayList;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;

class DefensiveRecordCopiesTest {
    @Test
    void callToolResultCopiesAndNormalizesContent() {
        List<Content> mutable = new ArrayList<>();
        mutable.add(new Content("text", "ok"));
        CallToolResult result = new CallToolResult(mutable, false);
        mutable.clear();

        assertEquals(1, result.content().size());
        assertEquals("ok", result.text());
        assertThrows(UnsupportedOperationException.class, () -> result.content().clear());
        assertEquals(List.of(), new CallToolResult(null, true).content());
        List<Content> withNull = new ArrayList<>();
        withNull.add(null);
        assertThrows(NullPointerException.class, () -> new CallToolResult(withNull, false));
    }

    @Test
    void launchSpecCopiesAndNormalizesBaseCommand() {
        List<String> mutable = new ArrayList<>(List.of("java", "-cp", "app.jar"));
        LaunchSpec spec = new LaunchSpec(mutable, "app.jar");
        mutable.add("--mutated");

        assertEquals(List.of("java", "-cp", "app.jar"), spec.baseCommand());
        assertThrows(UnsupportedOperationException.class, () -> spec.baseCommand().add("x"));
        assertEquals(List.of(), new LaunchSpec(null, "app.jar").baseCommand());
        List<String> withNull = new ArrayList<>();
        withNull.add(null);
        assertThrows(NullPointerException.class, () -> new LaunchSpec(withNull, "app.jar"));
    }
}
