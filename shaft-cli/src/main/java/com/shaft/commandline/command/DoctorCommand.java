package com.shaft.commandline.command;

import com.shaft.commandline.runtime.ConnectionFactory;
import com.shaft.commandline.runtime.McpConnector;
import com.shaft.commandline.runtime.ToolInvoker;
import com.shaft.commandline.runtime.ToolOptions;
import com.shaft.commandline.util.Json;
import org.jspecify.annotations.Nullable;
import picocli.CommandLine.Command;
import picocli.CommandLine.Mixin;
import picocli.CommandLine.Model.CommandSpec;
import picocli.CommandLine.Option;
import picocli.CommandLine.Parameters;
import picocli.CommandLine.Spec;

import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.concurrent.Callable;

/**
 * Curated doctor shortcuts across trace analysis, Allure failure triage, fix suggestions, and labels (#8339).
 */
@Command(mixinStandardHelpOptions = true,
        name = "doctor", description = "Doctor shortcuts: analyze | analyze-allure | analyze-trace | suggest | local-ai-status | cause-label.")
public final class DoctorCommand implements Callable<Integer> {

    private static final Map<String, String> ACTIONS = Map.of(
            "analyze", "doctor_analyze_trace",
            "analyze-trace", "doctor_analyze_trace",
            "analyze-allure", "doctor_analyze_failed_allure",
            "suggest", "doctor_suggest_fix",
            "local-ai-status", "doctor_managed_local_ai_status",
            "cause-label", "doctor_cause_label",
            "env", "doctor_env_preflight");

    @Parameters(index = "0", paramLabel = "ACTION", description = "analyze | analyze-allure | analyze-trace | suggest | local-ai-status | cause-label")
    private String action = "";

    @Parameters(index = "1..*", paramLabel = "key=value", description = "Path, results directory, or key=value pairs.")
    private List<String> keyValues = new ArrayList<>();

    @Option(names = "--results-dir", description = "Allure results directory for analyze-allure / analyze")
    private @Nullable String resultsDir;
    @Option(names = "--collapse-noise", description = "Highlight collapsed first real error lines (default true)")
    private boolean collapseNoise = true;

    @Mixin
    private ToolOptions options = new ToolOptions();

    @SuppressWarnings("NullAway.Init")
    @Spec
    private CommandSpec spec;

    private final McpConnector factory;

    /** Uses the real connection factory. */
    public DoctorCommand() {
        this(new ConnectionFactory());
    }

    /** @param factory the connection factory */
    public DoctorCommand(McpConnector factory) {
        this.factory = factory;
    }

    @Override
    public Integer call() {
        String normalized = action == null ? "" : action.trim().toLowerCase(Locale.ROOT);
        String tool = AliasSupport.resolve(ACTIONS, normalized, "doctor", spec.commandLine().getErr());
        if (tool == null) {
            return 2;
        }
        List<String> forwarded = new ArrayList<>(keyValues);
        if ("analyze".equals(normalized) && shouldRouteToAllure()) {
            tool = "doctor_analyze_failed_allure";
        }
        String resolvedResults = resolveResultsDir();
        if ("doctor_analyze_failed_allure".equals(tool)
                && !resolvedResults.isBlank()
                && forwarded.stream().noneMatch(s -> s.startsWith("allureResultPaths="))) {
            forwarded.removeIf(s -> !s.contains("="));
            forwarded.add("allureResultPaths=" + Json.MAPPER.writeValueAsString(List.of(resolvedResults)));
        }
        if (!collapseNoise && forwarded.stream().noneMatch(s -> s.startsWith("collapseNoise="))) {
            forwarded.add("collapseNoise=false");
        }
        return ToolInvoker.invoke(factory, tool, options, forwarded, false,
                spec.commandLine().getOut(), spec.commandLine().getErr());
    }

    private String resolveResultsDir() {
        if (resultsDir != null && !resultsDir.isBlank()) {
            return resultsDir.trim();
        }
        return keyValues.stream().filter(s -> !s.contains("=")).findFirst().orElse("").trim();
    }

    private boolean shouldRouteToAllure() {
        if (resultsDir != null && !resultsDir.isBlank()) {
            return true;
        }
        String firstNonKv = resolveResultsDir();
        if (firstNonKv.isBlank()) {
            return false;
        }
        if (firstNonKv.contains("allure-results")) {
            return true;
        }
        return Files.isDirectory(Path.of(firstNonKv));
    }
}
