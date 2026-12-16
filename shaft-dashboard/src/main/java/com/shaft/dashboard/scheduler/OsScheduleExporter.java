package com.shaft.dashboard.scheduler;

import com.shaft.dashboard.runner.TestRunner;

import java.nio.file.Path;
import java.util.List;
import java.util.Map;

/**
 * Package-private compatibility delegator to {@link com.shaft.dashboard.ci.OsScheduleExporter}.
 */
final class OsScheduleExporter {

    private OsScheduleExporter() {
        throw new IllegalStateException("Utility class");
    }

    static Map<String, Object> export(
            Path repoRoot,
            TestRunner testRunner,
            String cleanId,
            Map<String, Object> pipeline,
            List<String> days) {
        return com.shaft.dashboard.ci.OsScheduleExporter.export(repoRoot, testRunner, cleanId, pipeline, days);
    }
}
