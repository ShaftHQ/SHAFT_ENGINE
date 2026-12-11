package com.shaft.commandline.command;

import com.shaft.capture.cli.CaptureCli;
import com.shaft.commandline.mcp.CallToolResult;
import com.shaft.commandline.mcp.McpClient;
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
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.node.ObjectNode;

import java.io.IOException;
import java.io.PrintWriter;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.Callable;

/**
 * Curated capture shortcuts across UI recording, blocking live {@code capture record},
 * checkpoints, mode switching, live locator picking, API traffic capture, and codegen (#8338).
 */
@Command(mixinStandardHelpOptions = true,
        name = "capture",
        description = "Capture shortcuts: start | stop | status | record | record-at-target | checkpoint | mode | pick-locator | candidates | code | step-delete | step-reorder | api-start | api-status | api-transactions | api-leaves | api-stop | api-generate. Start auth reuse: loadStoragePath / saveStoragePath / userDataDirectory (CLI --load-storage / --save-storage / --user-data-dir).")
public final class CaptureCommand implements Callable<Integer> {

    private static final Map<String, String> ACTIONS = Map.ofEntries(
            Map.entry("start", "capture_start"),
            Map.entry("stop", "capture_stop"),
            Map.entry("status", "capture_status"),
            Map.entry("record", "capture_start"),
            Map.entry("record-at-target", "capture_start"),
            Map.entry("checkpoint", "capture_checkpoint"),
            Map.entry("mode", "capture_set_mode"),
            Map.entry("pick-locator", "capture_pick_locator"),
            Map.entry("candidates", "capture_target_candidates"),
            Map.entry("code", "capture_code_blocks"),
            Map.entry("hybrid", "capture_hybrid_bundle"),
            Map.entry("step-delete", "capture_step_delete"),
            Map.entry("step-reorder", "capture_step_reorder"),
            Map.entry("api-start", "capture_api_start"),
            Map.entry("api-status", "capture_api_status"),
            Map.entry("api-transactions", "capture_api_transactions"),
            Map.entry("api-leaves", "capture_api_response_leaves"),
            Map.entry("api-stop", "capture_api_stop"),
            Map.entry("api-generate", "capture_api_generate"));

    @Parameters(index = "0", paramLabel = "ACTION",
            description = "start | stop | status | record | record-at-target | checkpoint | mode | pick-locator | candidates | code | step-delete | step-reorder | api-start | api-status | api-transactions | api-leaves | api-stop | api-generate")
    private String action = "";

    @Parameters(index = "1..*", paramLabel = "key=value",
            description = "Target URL, mode, or key=value pairs.")
    private List<String> keyValues = new ArrayList<>();

    @Option(names = "--url", description = "Target URL for start/record")
    private @Nullable String url;
    @Option(names = "--browser", description = "Browser (chrome|firefox|edge|safari)")
    private @Nullable String browser;
    @Option(names = "--backend", description = "Recorder backend (webdriver|playwright)")
    private @Nullable String backend;
    @Option(names = "--output-dir", description = "Generated output project root")
    private @Nullable String outputDir;
    @Option(names = "--output-path", description = "Recording output JSON path")
    private @Nullable String outputPath;
    @Option(names = "--class-name", description = "Generated test class name")
    private @Nullable String className;
    @Option(names = "--package", description = "Generated test Java package")
    private @Nullable String packageName;
    @Option(names = "--emit-page-object", description = "Also generate a fluent Page Object class")
    private boolean emitPageObject;
    @Option(names = "--pages-package", description = "Package for emitted Page Object classes")
    private @Nullable String pagesPackage;
    @Option(names = "--target-source", description = "Target Java source file for record-at-target")
    private @Nullable String targetSource;
    @Option(names = "--target-method", description = "Method anchor inside --target-source")
    private @Nullable String targetMethod;
    @Option(names = "--insert-after", description = "Insertion anchor/line inside --target-source")
    private @Nullable String insertAfter;
    @Option(names = "--replay", description = "Run generated replay verification after codegen")
    private boolean replay;
    @Option(names = "--poll-interval-ms", description = "Polling interval in milliseconds during blocking capture record")
    private long pollIntervalMs = 500L;
    @Option(names = "--kind", description = "Checkpoint kind (assert_text|assert_visible|assert_url|screenshot|ASSERTION|USER_MARKER)")
    private @Nullable String kind;
    @Option(names = "--locator", description = "Element locator for checkpoint or highlight")
    private @Nullable String locator;
    @Option(names = "--expected", description = "Expected assertion value for checkpoint")
    private @Nullable String expected;
    @Option(names = "--description", description = "Checkpoint description")
    private @Nullable String description;
    @Option(names = "--mode", description = "Recorder mode (record|inspect|assert|paused)")
    private @Nullable String mode;
    @Option(names = "--wait-seconds", description = "Seconds to wait in pick-locator mode")
    private int waitSeconds = 30;
    @Option(names = "--highlight", description = "Highlight matched element after pick-locator")
    private boolean highlight;
    @Option(names = "--source", description = "Repository or source path for capture candidates")
    private @Nullable String sourcePath;
    @Option(names = "--max-results", description = "Max candidate results")
    private int maxResults = 20;
    @Option(names = "--target", description = "API capture target (web|mobile)")
    private @Nullable String apiTarget;
    @Option(names = "--port", description = "API capture port hint")
    private @Nullable Integer apiPort;
    @Option(names = "--filter", description = "URL/host filter glob for api-start or api-transactions")
    private @Nullable String filter;
    @Option(names = "--transaction-id", description = "API transaction id for api-leaves")
    private @Nullable String transactionId;
    @Option(names = "--limit", description = "Max transactions returned")
    private @Nullable Integer limit;
    @Option(names = "--goal", description = "Optional session goal")
    private @Nullable String sessionGoal;
    @Option(names = "--overwrite", description = "Overwrite existing generated files")
    private boolean overwrite;

    @Mixin
    private ToolOptions options = new ToolOptions();

    @SuppressWarnings("NullAway.Init")
    @Spec
    private CommandSpec spec;

    private final McpConnector factory;
    private final InteractiveWaiter waiter;

    /** Waits between polls or checks whether the user hit Enter in stdin during blocking capture record. */
    interface InteractiveWaiter {
        boolean enterPressed() throws IOException;
        void sleepMillis(long millis) throws InterruptedException;
    }

    /** Uses the real connection factory and standard input/Thread sleep. */
    public CaptureCommand() {
        this(new ConnectionFactory(), defaultWaiter());
    }

    /** @param factory the connection factory */
    public CaptureCommand(McpConnector factory) {
        this(factory, defaultWaiter());
    }

    CaptureCommand(McpConnector factory, InteractiveWaiter waiter) {
        this.factory = factory;
        this.waiter = waiter;
    }

    private static InteractiveWaiter defaultWaiter() {
        return new InteractiveWaiter() {
            @Override
            public boolean enterPressed() throws IOException {
                if (System.in.available() > 0) {
                    int b = System.in.read();
                    return b == '\n' || b == '\r';
                }
                return false;
            }

            @Override
            public void sleepMillis(long millis) throws InterruptedException {
                Thread.sleep(Math.max(50L, millis));
            }
        };
    }

    @Override
    public Integer call() {
        String normalizedAction = action == null ? "" : action.trim().toLowerCase(Locale.ROOT);
        String tool = AliasSupport.resolve(ACTIONS, normalizedAction, "capture", spec.commandLine().getErr());
        if (tool == null) {
            return 2;
        }
        return switch (normalizedAction) {
            case "record" -> runBlockingRecord(false);
            case "record-at-target" -> runBlockingRecord(true);
            case "pick-locator" -> runPickLocator();
            default -> {
                List<String> merged = buildKeyValues(normalizedAction);
                yield ToolInvoker.invoke(factory, tool, options, merged, true,
                        spec.commandLine().getOut(), spec.commandLine().getErr());
            }
        };
    }

    private int runBlockingRecord(boolean requireTarget) {
        PrintWriter out = spec.commandLine().getOut();
        PrintWriter err = spec.commandLine().getErr();
        int preflight = validateRecordFlags(requireTarget, err);
        if (preflight != 0) {
            return preflight;
        }
        boolean wantHeadless = Boolean.TRUE.equals(options.headless);
        ToolOptions startOpts = copyOptions(wantHeadless);
        List<String> startKv = buildStartKv(wantHeadless);
        try (McpClient client = openClient(startOpts, true)) {
            CallToolResult started = client.callTool("capture_start", ToolInvoker.buildArguments("capture_start", startOpts, startKv));
            if (started.isError()) {
                err.println(started.text());
                err.flush();
                return 1;
            }
            if (!options.json) {
                out.println("Recorder active in browser. Interact with the page and click [Stop] in the SHAFT overlay (or press Enter here) to finish and generate code...");
                out.flush();
            }
            PollResult poll = pollUntilRecordingStopped(client, extractSessionOutputPath(started.text()));
            String recordedOutputPath = resolveRecordedPathAfterStop(client, poll);
            return invokeGeneratedCodegen(recordedOutputPath, out, err);
        } catch (InterruptedException ie) {
            Thread.currentThread().interrupt();
            err.println("Interrupted while waiting for recording.");
            return 1;
        } catch (IOException ioe) {
            err.println("Capture record I/O error: " + ioe.getMessage());
            return 1;
        }
    }

    private record PollResult(String outputPath, boolean userStoppedInOverlay, boolean cancelled) {
    }

    private int validateRecordFlags(boolean requireTarget, PrintWriter err) {
        if (requireTarget && (targetSource == null || targetSource.isBlank())) {
            err.println("shaft-cli capture record-at-target requires --target-source <path.java>.");
            err.flush();
            return 2;
        }
        if (options.headed && Boolean.TRUE.equals(options.headless)) {
            err.println("Conflicting flags: pass either --headed or --headless.");
            err.flush();
            return 2;
        }
        return 0;
    }

    private List<String> buildStartKv(boolean wantHeadless) {
        String targetUrl = firstNonBlank(url, firstPositionalNonKv());
        List<String> startKv = new ArrayList<>(kvOnly());
        addIfSet(startKv, "targetUrl", targetUrl.isBlank() ? "about:blank" : targetUrl);
        addIfSet(startKv, "browser", browser);
        addIfSet(startKv, "outputPath", outputPath);
        addIfSet(startKv, "sessionGoal", sessionGoal);
        if (!wantHeadless) {
            addIfSet(startKv, "headless", "false");
        }
        return startKv;
    }

    private PollResult pollUntilRecordingStopped(McpClient client, String initialPath)
            throws IOException, InterruptedException {
        String recordedOutputPath = initialPath;
        long deadline = System.currentTimeMillis() + 600_000L;
        while (System.currentTimeMillis() < deadline) {
            if (waiter.enterPressed()) {
                return new PollResult(recordedOutputPath, false, true);
            }
            CallToolResult statusRes = client.callTool("capture_status", Json.newObject());
            if (statusRes.isError()) {
                break;
            }
            PollResult polled = inspectPollStatus(tryParseJson(statusRes.text()), recordedOutputPath);
            if (polled != null) {
                return polled;
            }
            waiter.sleepMillis(pollIntervalMs);
        }
        return new PollResult(recordedOutputPath, false, false);
    }

    private static @Nullable PollResult inspectPollStatus(@Nullable JsonNode statusJson, String currentPath) {
        if (statusJson == null) {
            return null;
        }
        String statusPath = statusJson.path("webStatus").path("outputPath").asText("");
        String resolvedPath = statusPath.isBlank() ? currentPath : statusPath;
        if (statusJson.path("recorderStoppedByUser").asBoolean(false)) {
            return new PollResult(resolvedPath, true, false);
        }
        String state = statusJson.path("webStatus").path("state").asText("");
        if (Set.of("COMPLETED", "INCOMPLETE", "FAILED", "NOT_RUNNING").contains(state)) {
            return new PollResult(resolvedPath, false, false);
        }
        return null;
    }

    private String resolveRecordedPathAfterStop(McpClient client, PollResult poll) {
        String recordedOutputPath = poll.outputPath();
        if (poll.cancelled() || !poll.userStoppedInOverlay()) {
            ObjectNode stopArgs = Json.newObject();
            stopArgs.put("discard", false);
            CallToolResult stopRes = client.callTool("capture_stop", stopArgs);
            if (!stopRes.isError() && recordedOutputPath.isBlank()) {
                recordedOutputPath = extractSessionOutputPath(stopRes.text());
            }
        }
        return recordedOutputPath.isBlank() ? defaultLatestRecording() : recordedOutputPath;
    }

    private int invokeGeneratedCodegen(String sessionPath, PrintWriter out, PrintWriter err) {
        if (sessionPath == null || sessionPath.isBlank()) {
            err.println("No capture session file was produced to generate code from.");
            err.flush();
            return 1;
        }
        List<String> args = buildCodegenArgs(sessionPath);
        int exit = CaptureCli.run(args.toArray(new String[0]), List.of());
        if (exit == 0) {
            out.println("{\"status\":\"recorded\",\"sessionPath\":\"" + sessionPath.replace("\"", "\\\"") + "\"}");
            out.flush();
        }
        return exit;
    }

    private List<String> buildCodegenArgs(String sessionPath) {
        List<String> args = new ArrayList<>();
        args.add("generate");
        args.add("--session");
        args.add(sessionPath);
        args.add("--output-dir");
        args.add(outputDir == null || outputDir.isBlank() ? "." : outputDir.trim());
        appendCodegenValueFlag(args, "--backend", backend);
        appendCodegenValueFlag(args, "--package", packageName);
        appendCodegenValueFlag(args, "--class-name", className);
        appendCodegenValueFlag(args, "--pages-package", pagesPackage);
        if (emitPageObject) {
            args.add("--emit-page-object");
        }
        appendCodegenTargetAnchor(args);
        if (overwrite) {
            args.add("--overwrite");
        }
        if (replay) {
            args.add("--replay");
        }
        return args;
    }

    private static void appendCodegenValueFlag(List<String> args, String flag, @Nullable String value) {
        if (value != null && !value.isBlank()) {
            args.add(flag);
            args.add(value.trim());
        }
    }

    private void appendCodegenTargetAnchor(List<String> args) {
        String anchor = firstNonBlank(targetMethod, insertAfter);
        if (targetSource != null && !targetSource.isBlank() && !anchor.isBlank()) {
            args.add("--target-source");
            args.add(targetSource.trim());
            args.add("--insert-after");
            args.add(anchor);
        }
    }

    private int runPickLocator() {
        PrintWriter out = spec.commandLine().getOut();
        PrintWriter err = spec.commandLine().getErr();
        try (McpClient client = openClient(options, false)) {
            ObjectNode inspectMode = Json.newObject();
            inspectMode.put("mode", "inspect");
            client.callTool("capture_set_mode", inspectMode);
            ObjectNode pickArgs = ToolInvoker.buildArguments("capture_pick_locator", options, kvOnly());
            if (waitSeconds > 0 && !pickArgs.has("waitSeconds")) {
                pickArgs.put("waitSeconds", waitSeconds);
            }
            CallToolResult res = client.callTool("capture_pick_locator", pickArgs);
            if (highlight && !res.isError()) {
                JsonNode json = tryParseJson(res.text());
                String winner = json != null ? json.path("snippet").asText("") : "";
                if (!winner.isBlank() && locator != null && !locator.isBlank()) {
                    ObjectNode hlArgs = Json.newObject();
                    hlArgs.put("locator", locator);
                    client.callTool("element_highlight", hlArgs);
                }
            }
            PrintWriter target = res.isError() ? err : out;
            target.println(res.text());
            target.flush();
            return res.isError() ? 1 : 0;
        }
    }

    private List<String> buildKeyValues(String normalizedAction) {
        List<String> merged = new ArrayList<>(kvOnly());
        switch (normalizedAction) {
            case "start" -> {
                addIfSet(merged, "targetUrl", firstNonBlank(url, firstPositionalNonKv()));
                addIfSet(merged, "browser", browser);
                addIfSet(merged, "outputPath", outputPath);
                addIfSet(merged, "sessionGoal", sessionGoal);
                if (options.headless == null && !options.headed && merged.stream().noneMatch(s -> s.startsWith("headless="))) {
                    merged.add("headless=false");
                }
            }
            case "checkpoint" -> {
                addIfSet(merged, "kind", kind);
                String resolvedDesc = firstNonBlank(description, buildCheckpointDescription());
                addIfSet(merged, "description", resolvedDesc);
            }
            case "mode" -> addIfSet(merged, "mode", firstNonBlank(mode, firstPositionalNonKv()));
            case "candidates" -> {
                addIfSet(merged, "repositoryPath", firstNonBlank(sourcePath, "."));
                merged.add("maxResults=" + Math.max(1, maxResults));
            }
            case "api-start" -> {
                addIfSet(merged, "targetUrl", firstNonBlank(url, firstPositionalNonKv()));
                addIfSet(merged, "browser", browser);
                addIfSet(merged, "outputPath", outputPath);
                if (apiPort != null && apiPort > 0) {
                    merged.add("port=" + apiPort);
                }
                if ("mobile".equalsIgnoreCase(apiTarget)) {
                    merged.add("mobilePlatform=Android");
                }
            }
            case "api-transactions" -> {
                if (limit != null) {
                    merged.add("limit=" + limit);
                }
                addIfSet(merged, "includePattern", filter);
            }
            case "api-leaves" -> addIfSet(merged, "transactionId", transactionId);
            case "api-generate" -> {
                addIfSet(merged, "className", className);
                addIfSet(merged, "packageName", packageName);
                addIfSet(merged, "outputDirectory", outputDir);
            }
            default -> {
                // Keep caller key=value tokens verbatim.
            }
        }
        return merged;
    }

    private String buildCheckpointDescription() {
        List<String> parts = new ArrayList<>();
        if (kind != null && !kind.isBlank()) {
            parts.add(kind.trim());
        }
        if (locator != null && !locator.isBlank()) {
            parts.add("locator=" + locator.trim());
        }
        if (expected != null && !expected.isBlank()) {
            parts.add("expected=" + expected.trim());
        }
        return parts.isEmpty() ? "" : String.join(" ", parts);
    }

    private McpClient openClient(ToolOptions opts, boolean autoStartIfMissing) {
        if (factory instanceof ConnectionFactory cf) {
            Boolean headless = opts.headed ? Boolean.FALSE : opts.headless;
            return cf.connect(true, opts.stdioOk, opts.sessionName, opts.autoSession || autoStartIfMissing, null, headless);
        }
        return factory.connect(true, opts.stdioOk);
    }

    private ToolOptions copyOptions(boolean wantHeadless) {
        ToolOptions copy = new ToolOptions();
        copy.json = options.json;
        copy.argsJson = options.argsJson;
        copy.stdioOk = options.stdioOk;
        copy.stateless = options.stateless;
        copy.compact = options.compact;
        copy.refsOnly = options.refsOnly;
        copy.sessionName = options.sessionName;
        copy.autoSession = options.autoSession;
        copy.headless = wantHeadless;
        copy.headed = !wantHeadless;
        return copy;
    }

    private List<String> kvOnly() {
        return keyValues.stream().filter(s -> s.contains("=")).toList();
    }

    private String firstPositionalNonKv() {
        return keyValues.stream().filter(s -> !s.contains("=")).findFirst().orElse("");
    }

    private static void addIfSet(List<String> out, String key, @Nullable String value) {
        if (value != null && !value.isBlank() && out.stream().noneMatch(s -> s.startsWith(key + "="))) {
            out.add(key + "=" + value.trim());
        }
    }

    private static String firstNonBlank(@Nullable String a, @Nullable String b) {
        if (a != null && !a.isBlank()) {
            return a.trim();
        }
        return b == null ? "" : b.trim();
    }

    private static @Nullable JsonNode tryParseJson(String text) {
        if (text == null || text.isBlank()) {
            return null;
        }
        try {
            return Json.MAPPER.readTree(text);
        } catch (RuntimeException ignored) {
            return null;
        }
    }

    private static String extractSessionOutputPath(String jsonText) {
        JsonNode node = tryParseJson(jsonText);
        if (node == null) {
            return "";
        }
        String p = node.path("webStatus").path("outputPath").asText("");
        if (!p.isBlank()) {
            return p;
        }
        return node.path("outputPath").asText("");
    }

    private static String defaultLatestRecording() {
        Path newest = CodegenCommand.newestRecording(Path.of("target", "shaft-capture", "recordings"));
        if (newest == null) {
            newest = CodegenCommand.newestRecording(Path.of("recordings"));
        }
        return newest == null ? "" : newest.toString();
    }
}
