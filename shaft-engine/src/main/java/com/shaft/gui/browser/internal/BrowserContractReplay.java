package com.shaft.gui.browser.internal;

import com.shaft.tools.io.internal.HttpContractRecorder;

import java.util.List;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * Builds {@link BrowserNetworkInterceptionRule} instances from recorded HTTP contracts without
 * coupling {@link HttpContractRecorder} back to {@code com.shaft.gui.*}.
 */
public final class BrowserContractReplay {
    private BrowserContractReplay() {
        throw new IllegalStateException("Utility class");
    }

    /**
     * Builds browser replay rules from a recorded contract file.
     *
     * @param contractFilePath source JSON contract path
     * @return replay rules that return recorded responses
     */
    public static List<BrowserNetworkInterceptionRule> browserReplayRules(String contractFilePath) {
        List<HttpContractRecorder.Interaction> replayable = HttpContractRecorder.replayableInteractions(contractFilePath);
        AtomicInteger cursor = new AtomicInteger();
        return List.of(BrowserNetworkInterceptionRule.mock(
                request -> HttpContractRecorder.matchesAny(replayable, request),
                request -> HttpContractRecorder.toBrowserResponse(
                        HttpContractRecorder.nextReplayInteraction(replayable, cursor, request))));
    }
}
