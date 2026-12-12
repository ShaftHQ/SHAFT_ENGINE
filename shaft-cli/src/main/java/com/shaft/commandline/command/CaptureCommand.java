package com.shaft.commandline.command;

import com.shaft.capture.cli.CaptureCli;
import com.shaft.commandline.mcp.CallToolResult;
import com.shaft.commandline.mcp.Content;
import com.shaft.commandline.mcp.McpClient;
import com.shaft.commandline.runtime.CaptureDelegate;
import com.shaft.commandline.runtime.ConnectionFactory;
import com.shaft.commandline.runtime.McpConnector;
import com.shaft.commandline.runtime.ToolInvoker;
import com.shaft.commandline.runtime.ToolOptions;
import com.shaft.commandline.util.Json;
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
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.concurrent.Callable;

/**
 * Curated capture shortcuts and blocking interactive live recorder ({@code shaft-cli capture record})
 * for Web, API, and Mobile sessions (#8338).
 */
@Command(mixinStandardHelpOptions = true,
        name = "capture",
        description = "Capture shortcuts: record | record-at-target | start | stop | status | code | checkpoint | mode | pick-locator | candidates | step-delete | step-reorder | api-start | api-status | api-transactions | api-leaves | api-stop | api-generate.")
public final class CaptureCommand implements Callable<Integer> {

    private static final Map<String, String> ACTIONS = Map.ofEntries(
            Map.entry("start", "capture_start"),
            Map.entry("stop", "capture_stop"),
            Map.entry("status", "capture_status"),
            Map.entry("code", "capture_code_blocks"),
            Map.entry("hybrid", "capture_hybrid_bundle"),
            Map.entry("step-delete", "capture_step_delete"),
            Map.entry("step-reorder", "capture_step_reorder"),
            Map.entry("checkpoint", "capture_checkpoint"),
            Map.entry("mode", "capture_set_mode"),
            Map.entry("pick-locator", "capture_pick_locator"),
            Map.entry("candidates", "capture_target_candidates"),
            Map.entry("api-start", "capture_api_start"),
            Map.entry("api-status", "capture_api_status"),
            Map.entry("api-transactions", "capture_api_transactions"),
            Map.entry("api-leaves", "capture_api_response_leaves"),
            Map.entry("api-stop", "capture_api_stop"),
            Map.entry("api-generate", "capture_api_generate"));

    @Parameters(index = "0", paramLabel = "ACTION",
            description = "record | record-at-target | start | stop | status | code | checkpoint | mode | pick-locator | candidates | step-delete | step-reorder | api-start | api-status | api-transactions | api-leaves | api-stop | api-generate")
    private String action = "";

    @Parameters(index = "1..*", paramLabel = "key=value",
            description = "URL/mode token or key=value pairs.")
    private List<String> keyValues = new ArrayList<>();

    @Option(names = "--url", description = "Initial target URL for capture start or record.")
    private String url = "";

    @Option(names = "--browser", description = "Target browser: chrome, firefox, edge, or safari.")
    private String browser = "";

    @Option(names = "--backend", description = "Codegen backend: webdriver (default) or playwright.")
    private String backend = "webdriver";

    @Option(names = "--output-dir", description = "Generated test project root directory.")
    private String outputDir = "";

    @Option(names = "--class-name", description = "Generated test class name.")
    private String className = "";

    @Option(names = "--package", description = "Generated test Java package.")
    private String packageName = "";

    @Option(names = "--emit-page-object", description = "Emit src/main/java/<pages-package>/<Name>Page.java alongside @Test.")
    private boolean emitPageObject;

    @Option(names = "--pages-package", description = "Target Java package for generated Page Object (default: pages).")
    private String pagesPackage = "pages";

    @Option(names = "--target-source", description = "Existing Java source file for in-place record-at-target splicing.")
    private String targetSource = "";

    @Option(names = "--target-method", description = "Existing Java method name to insert captured steps into.")
    private String targetMethod = "";

    @Option(names = "--insert-after", description = "Target anchor text or line marker for insertion.")
    private String insertAfter = "";

    @Option(names = "--replay", description = "Run verification replay immediately after generating code.")
    private boolean replay;

    @Option(names = "--poll-interval-ms", description = "Status polling interval in milliseconds while blocking (default: 500).")
    private long pollIntervalMs = 500L;

    @Option(names = "--kind", description = "Checkpoint kind: assert_text | assert_visible | assert_url | screenshot | USER_MARKER | ASSERTION.")
    private String kind = "";

    @Option(names = "--locator", description = "Optional locator associated with a checkpoint.")
    private String locator = "";

    @Option(names = "--expected", description = "Optional expected value for an assertion checkpoint.")
    private String expected = "";

    @Option(names = "--description", description = "Human description for a checkpoint.")
    private String description = "";

    @Option(names = "--wait-seconds", description = "Seconds to wait for a picked locator in inspect mode (0 = single poll).")
    private int waitSeconds;

    @Option(names = "--highlight", description = "Highlight the winning picked locator in the live browser.")
    private boolean highlight;

    @Option(names = "--source", description = "Workspace root or source path for candidates lookup.")
    private String source = ".";

    @Option(names = "--max-results", description = "Maximum candidate entries to return.")
    private int maxResults = 25;

    @Option(names = "--target", description = "API capture target: web or mobile.")
    private String apiTarget = "";

    @Option(names = "--port", description = "MITM port hint for mobile API capture.")
    private int apiPort;

    @Option(names = "--filter", description = "Glob filter or exclude pattern for API capture.")
    private String filter = "";

    @Option(names = "--transaction-id", description = "Transaction id for api-leaves inspection.")
    private String transactionId = "";

    @Mixin
    private ToolOptions options = new ToolOptions();

    @SuppressWarnings("NullAway.Init")
    @Spec
    private CommandSpec spec;

    private final McpConnector factory;
    private final CaptureDelegate codegenDelegate;

    /** Uses the real connection factory and {@link CaptureCli}. */
    public CaptureCommand() {
        this(new ConnectionFactory(), CaptureCli::run);
    }

    /** @param factory the connection factory */
    public CaptureCommand(McpConnector factory) {
        this(factory, CaptureCli::run);
    }

    CaptureCommand(McpConnector factory, CaptureDelegate codegenDelegate) {
        this.factory = factory;
        this.codegenDelegate = codegenDelegate;
    }

    @Override
    public Integer call() {
        String normalized = action == null ? "" : action.trim().toLowerCase(Locale.ROOT);
        if ("record".equals(normalized) || "record-at-target".equals(normalized)) {
            return runBlockingRecord("record-at-target".equals(normalized));
        }
        String tool = AliasSupport.resolve(ACTIONS, action, "capture", spec.commandLine().getErr());
        if (tool == null) {
            return 2;
        }
        List<String> normalizedKeyValues = adaptKeyValues(normalized, keyValues);
        if ("start".equals(normalized) && options.headless == null && !options.headed) {
            // Wave 1 (#8338): interactive `capture start` defaults to headed unless --headless was set.
            options.headed = true;
        }
        if ("pick-locator".equals(normalized) && waitSeconds > 0) {
            return pollPickLocator();
        }
        return ToolInvoker.invoke(factory, tool, options, normalizedKeyValues, true,
                spec.commandLine().getOut(), spec.commandLine().getErr());
    }

    private List<String> adaptKeyValues(String normalized, List<String> raw) {
        List<String> out = new ArrayList<>();
        List<String> positional = splitPositional(raw, out);
        switch (normalized) {
            case "start" -> {
                putOption(out, "targetUrl", !url.isBlank() ? url : firstOrEmpty(positional));
                putOption(out, "browser", browser);
            }
            case "checkpoint" -> {
                putOption(out, "kind", kind);
                putOption(out, "description", buildCheckpointDescription(firstOrEmpty(positional)));
            }
            case "mode" -> putOption(out, "mode", firstOrEmpty(positional));
            case "candidates" -> {
                putOption(out, "repositoryPath", !source.isBlank() ? source : firstOrEmpty(positional));
                if (maxResults > 0 && !hasKey(out, "maxResults")) {
                    out.add("maxResults=" + maxResults);
                }
            }
            case "api-start" -> adaptApiStartArgs(out);
            case "api-transactions" -> putOption(out, "excludePattern", filter);
            case "api-leaves" -> {
                putOption(out, "sessionPath", firstOrEmpty(positional));
                putOption(out, "transactionId", transactionId);
            }
            case "api-generate" -> adaptApiGenerateArgs(out, positional);
            default -> { }
        }
        return out;
    }

    private static List<String> splitPositional(List<String> raw, List<String> out) {
        List<String> positional = new ArrayList<>();
        for (String item : raw) {
            (item.contains("=") ? out : positional).add(item);
        }
        return positional;
    }

    private static void putOption(List<String> out, String key, String value) {
        if (value != null && !value.isBlank() && !hasKey(out, key)) {
            out.add(key + "=" + value);
        }
    }

    private void adaptApiStartArgs(List<String> out) {
        putOption(out, "targetUrl", url);
        if ("mobile".equalsIgnoreCase(apiTarget)) {
            putOption(out, "mobilePlatform", "Android");
        }
        if (apiPort > 0) {
            putOption(out, "mobileDeviceLabel", "port:" + apiPort);
        }
        putOption(out, "excludeUrlRegex", filter);
    }

    private void adaptApiGenerateArgs(List<String> out, List<String> positional) {
        putOption(out, "sessionPath", firstOrEmpty(positional));
        putOption(out, "className", className);
        putOption(out, "packageName", packageName);
        putOption(out, "outputDirectory", outputDir);
        if (transactionId != null && !transactionId.isBlank() && !hasKey(out, "excludedTransactionIds")) {
            List<String> ids = java.util.Arrays.stream(transactionId.split(",", -1))
                    .map(String::trim).filter(s -> !s.isEmpty()).toList();
            out.add("excludedTransactionIds=" + Json.MAPPER.writeValueAsString(ids));
        }
    }

    private String buildCheckpointDescription(String fallbackPositional) {
        if (!description.isBlank()) {
            return description;
        }
        StringBuilder sb = new StringBuilder();
        if (!locator.isBlank()) {
            sb.append(locator.trim());
        }
        if (!expected.isBlank()) {
            if (!sb.isEmpty()) {
                sb.append(" -> ");
            }
            sb.append(expected.trim());
        }
        if (sb.isEmpty() && !fallbackPositional.isBlank()) {
            return fallbackPositional;
        }
        return sb.toString();
    }

    private int pollPickLocator() {
        long deadlineNanos = System.nanoTime() + (Math.max(1, waitSeconds) * 1_000_000_000L);
        long sleepMs = Math.max(100L, pollIntervalMs);
        PrintWriter out = spec.commandLine().getOut();
        PrintWriter err = spec.commandLine().getErr();
        try (McpClient client = openSessionClient(false)) {
            client.initialize();
            ObjectNode empty = Json.newObject();
            while (true) {
                CallToolResult res = client.callTool("capture_pick_locator", empty);
                String text = extractText(res);
                JsonNode parsed = tryParseJson(text);
                String snippet = parsed == null ? "" : parsed.path("snippet").asText("");
                if (!snippet.isBlank() || System.nanoTime() >= deadlineNanos) {
                    if (highlight && !snippet.isBlank()) {
                        ObjectNode hlArgs = Json.newObject();
                        hlArgs.put("locator", snippet);
                        client.callTool("element_highlight", hlArgs);
                    }
                    out.println(text);
                    out.flush();
                    return res.isError() ? 1 : 0;
                }
                Thread.sleep(sleepMs);
            }
        } catch (InterruptedException interrupted) {
            Thread.currentThread().interrupt();
            err.println("Interrupted while waiting for picked locator.");
            err.flush();
            return 1;
        }
    }

    private int runBlockingRecord(boolean requireTarget) {
        PrintWriter out = spec.commandLine().getOut();
        PrintWriter err = spec.commandLine().getErr();
        String targetUrl = !url.isBlank() ? url : keyValues.stream().filter(s -> !s.contains("=")).findFirst().orElse("");
        if (!validateRecordInputs(requireTarget, targetUrl, err)) {
            return 2;
        }
        try (McpClient client = openSessionClient(true)) {
            client.initialize();
            CallToolResult startRes = client.callTool("capture_start", buildStartArgs(targetUrl));
            if (startRes.isError()) {
                err.println(extractText(startRes));
                err.flush();
                return 1;
            }
            if (!options.json) {
                out.println("Recorder active in browser. Interact with the page and click [Stop] in the SHAFT overlay (or press Enter here) to finish and generate code...");
                out.flush();
            }
            RecordPollOutcome outcome = pollUntilStopped(client, extractOutputPath(tryParseJson(extractText(startRes))));
            String outputPath = ensureStoppedAndResolvePath(client, outcome);
            if (outputPath.isBlank()) {
                err.println("shaft-cli capture record: recording finished without an outputPath.");
                err.flush();
                return 1;
            }
            int genExit = codegenDelegate.run(buildCodegenArgs(outputPath).toArray(new String[0]), List.of());
            printRecordSummary(out, outputPath, genExit);
            return genExit;
        } catch (InterruptedException interrupted) {
            Thread.currentThread().interrupt();
            err.println("Interrupted while waiting for recording completion.");
            err.flush();
            return 1;
        }
    }

    private boolean validateRecordInputs(boolean requireTarget, String targetUrl, PrintWriter err) {
        if (targetUrl.isBlank()) {
            err.println("shaft-cli capture " + action + ": target URL is required (--url <url> or positional <url>).");
            err.flush();
            return false;
        }
        if (requireTarget && targetSource.isBlank()) {
            err.println("shaft-cli capture record-at-target: --target-source <path.java> is required.");
            err.flush();
            return false;
        }
        return true;
    }

    private ObjectNode buildStartArgs(String targetUrl) {
        ObjectNode startArgs = Json.newObject().put("targetUrl", targetUrl);
        if (!browser.isBlank()) {
            startArgs.put("browser", browser);
        }
        startArgs.put("headless", Boolean.TRUE.equals(options.headless) && !options.headed);
        return startArgs;
    }

    private record RecordPollOutcome(String outputPath, String lastState) { }

    private RecordPollOutcome pollUntilStopped(McpClient client, String initialPath) throws InterruptedException {
        long pollMs = Math.max(50L, pollIntervalMs);
        String outputPath = initialPath;
        String lastState = "ACTIVE";
        while (!enterPressedNonBlocking()) {
            JsonNode webStatus = unwrapWebStatus(tryParseJson(extractText(client.callTool("capture_status", Json.newObject()))));
            if (!webStatus.isEmpty()) {
                outputPath = outputPath.isBlank() ? webStatus.path("outputPath").asText("") : outputPath;
                lastState = webStatus.path("state").asText("");
                if (isTerminalOrOverlayStop(webStatus, lastState)) {
                    break;
                }
            }
            Thread.sleep(pollMs);
        }
        return new RecordPollOutcome(outputPath, lastState);
    }

    private static JsonNode unwrapWebStatus(JsonNode statusJson) {
        return statusJson.has("webStatus") && statusJson.get("webStatus").isObject()
                ? statusJson.get("webStatus")
                : statusJson;
    }

    private static boolean isTerminalOrOverlayStop(JsonNode webStatus, String state) {
        return webStatus.path("overlayStopRequested").asBoolean(false)
                || "COMPLETED".equalsIgnoreCase(state)
                || "INCOMPLETE".equalsIgnoreCase(state)
                || "DISCARDED".equalsIgnoreCase(state)
                || "FAILED".equalsIgnoreCase(state)
                || "NOT_RUNNING".equalsIgnoreCase(state);
    }

    private static String ensureStoppedAndResolvePath(McpClient client, RecordPollOutcome outcome) {
        String outputPath = outcome.outputPath();
        if (!"COMPLETED".equalsIgnoreCase(outcome.lastState())
                && !"DISCARDED".equalsIgnoreCase(outcome.lastState())) {
            CallToolResult stopRes = client.callTool("capture_stop", Json.newObject().put("discard", false));
            if (outputPath.isBlank()) {
                outputPath = extractOutputPath(tryParseJson(extractText(stopRes)));
            }
        }
        return outputPath;
    }

    private void printRecordSummary(PrintWriter out, String outputPath, int genExit) {
        if (!options.json) {
            out.println("Generated test from capture: " + outputPath);
            out.flush();
            return;
        }
        ObjectNode envelope = Json.newObject()
                .put("outputPath", outputPath)
                .put("emitPageObject", emitPageObject)
                .put("replay", replay)
                .put("codegenExitCode", genExit);
        out.println(Json.MAPPER.writeValueAsString(envelope));
        out.flush();
    }

    private List<String> buildCodegenArgs(String outputPath) {
        List<String> args = new ArrayList<>();
        args.add("generate");
        args.add("--session");
        args.add(outputPath);
        args.add("--backend");
        args.add(backend == null || backend.isBlank() ? "webdriver" : backend);
        addFlagIfNotBlank(args, "--output-dir", outputDir);
        addFlagIfNotBlank(args, "--class-name", className);
        addFlagIfNotBlank(args, "--package", packageName);
        if (emitPageObject) {
            args.add("--emit-page-object");
            addFlagIfNotBlank(args, "--pages-package", pagesPackage);
        }
        if (!targetSource.isBlank()) {
            args.add("--target-source");
            args.add(targetSource);
            args.add("--insert-after");
            args.add(!insertAfter.isBlank() ? insertAfter : (!targetMethod.isBlank() ? targetMethod : "perform"));
        }
        if (replay) {
            args.add("--replay");
        }
        return args;
    }

    private static void addFlagIfNotBlank(List<String> args, String flag, String value) {
        if (!value.isBlank()) {
            args.add(flag);
            args.add(value);
        }
    }

    private static boolean enterPressedNonBlocking() {
        try {
            if (System.in.available() <= 0) {
                return false;
            }
            int b = System.in.read();
            return b == '\n' || b == '\r';
        } catch (IOException ignored) {
            return false;
        }
    }

    private static String extractOutputPath(JsonNode root) {
        if (root == null) {
            return "";
        }
        String direct = root.path("outputPath").asText("");
        if (!direct.isBlank()) {
            return direct;
        }
        JsonNode web = root.path("webStatus");
        if (web.isObject()) {
            return web.path("outputPath").asText("");
        }
        return "";
    }

    private static String extractText(CallToolResult result) {
        if (result == null || result.content() == null) {
            return "";
        }
        return result.content().stream()
                .map(Content::text)
                .filter(t -> t != null && !t.isBlank())
                .findFirst()
                .orElse("");
    }

    private static JsonNode tryParseJson(String text) {
        if (text == null || text.isBlank()) {
            return Json.newObject();
        }
        try {
            return Json.MAPPER.readTree(text);
        } catch (RuntimeException ignored) {
            return Json.newObject();
        }
    }

    private McpClient openSessionClient(boolean defaultHeaded) {
        if (factory instanceof ConnectionFactory cf) {
            Boolean hl = options.headed ? Boolean.FALSE
                    : (options.headless != null ? options.headless : (defaultHeaded ? Boolean.FALSE : null));
            return cf.connect(true, options.stdioOk, options.sessionName, options.autoSession, null, hl);
        }
        return factory.connect(true, options.stdioOk);
    }

    private static String firstOrEmpty(List<String> list) {
        return list.isEmpty() ? "" : list.getFirst();
    }

    private static boolean hasKey(List<String> keyValues, String key) {
        String prefix = key + "=";
        return keyValues.stream().anyMatch(entry -> entry.startsWith(prefix));
    }
}
