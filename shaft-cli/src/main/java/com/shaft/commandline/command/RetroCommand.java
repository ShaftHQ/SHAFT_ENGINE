package com.shaft.commandline.command;

import com.shaft.commandline.runtime.ConnectionFactory;
import com.shaft.commandline.runtime.McpConnector;
import com.shaft.commandline.runtime.ToolInvoker;
import com.shaft.commandline.runtime.ToolOptions;
import com.shaft.commandline.util.Json;
import com.shaft.doctor.retro.RetroModels;
import com.shaft.doctor.retro.RetroStore;
import org.jspecify.annotations.Nullable;
import picocli.CommandLine.Command;
import picocli.CommandLine.Mixin;
import picocli.CommandLine.Model.CommandSpec;
import picocli.CommandLine.Option;
import picocli.CommandLine.Parameters;
import picocli.CommandLine.Spec;

import java.io.PrintWriter;
import java.nio.charset.StandardCharsets;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.concurrent.Callable;

/**
 * Smart trackable persistent retrospectives CLI ({@code shaft-cli retro}):
 * {@code brief}, {@code list}, {@code record}, {@code resolve}, and {@code promote}.
 */
@Command(
        mixinStandardHelpOptions = true,
        name = "retro",
        description = "Retrospective tracking shortcuts: brief, list, record, resolve, promote.")
public final class RetroCommand implements Callable<Integer> {

    private static final Map<String, String> ACTIONS = Map.ofEntries(
            Map.entry("brief", "retro_query"),
            Map.entry("list", "retro_query"),
            Map.entry("record", "retro_record"),
            Map.entry("resolve", "retro_update"),
            Map.entry("promote", "retro_update"));

    @Parameters(index = "0", arity = "0..1", paramLabel = "ACTION",
            description = "brief, list, record, resolve, promote")
    private String action = "brief";

    @Parameters(index = "1..*", paramLabel = "ARG",
            description = "Optional RETRO-<12hex> id or key=value pairs.")
    private List<String> extraArgs = new ArrayList<>();

    @Option(names = "--workspace", description = "Workspace root directory (defaults to current working directory).")
    private @Nullable Path workspace;

    @Option(names = "--surface", description = "Surface tag or filter (web, mobile, api, desktop, cli).")
    private @Nullable String surface;

    @Option(names = "--files", split = ",", description = "Comma-separated impacted workspace files.")
    private List<String> files = new ArrayList<>();

    @Option(names = "--top", description = "Maximum items to return for brief/list.")
    private @Nullable Integer top;

    @Option(names = "--status", description = "Status filter (open, in_progress, resolved, verified, wontfix, active, all).")
    private @Nullable String status;

    @Option(names = "--include-ephemeral", description = "Include Strike-1 ephemeral entries in list output.")
    private boolean includeEphemeral;

    @Option(names = "--title", description = "Failure title for record.")
    private @Nullable String title;

    @Option(names = "--signature", description = "Failure signature for record.")
    private @Nullable String signature;

    @Option(names = "--cause", description = "Cause category (LOCATOR, TIMING, ENVIRONMENT, PRODUCT, TEST).")
    private @Nullable String cause;

    @Option(names = "--severity", description = "Severity (low, medium, high, critical).")
    private @Nullable String severity;

    @Option(names = "--run-id", description = "Run identifier for Two-Strike distinct-run counting.")
    private @Nullable String runId;

    @Option(names = "--test-id", description = "Linked test identifier.")
    private @Nullable String testId;

    @Option(names = {"--detail", "--note"}, description = "Evidence detail or resolution/promotion note.")
    private @Nullable String detail;

    @Option(names = "--id", description = "Retrospective item identifier (RETRO-<12hex>).")
    private @Nullable String id;

    @Option(names = "--force-promote", description = "Promote immediately to persistent Strike-2 item on record.")
    private boolean forcePromote;

    @Option(names = "--live", description = "Dispatch via a live shaft-mcp server instead of local RetroStore.")
    private boolean live;

    @Mixin
    private ToolOptions options = new ToolOptions();

    @SuppressWarnings("NullAway.Init")
    @Spec
    private CommandSpec spec;

    private final McpConnector factory;

    /** Uses the real connection factory when {@code --live} is requested. */
    public RetroCommand() {
        this(new ConnectionFactory());
    }

    /**
     * @param factory MCP connection provider
     */
    public RetroCommand(McpConnector factory) {
        this.factory = factory;
    }

    @Override
    public Integer call() {
        PrintWriter out = spec.commandLine().getOut();
        PrintWriter err = spec.commandLine().getErr();
        String normalized = action == null || action.isBlank() ? "brief" : action.trim().toLowerCase(Locale.ROOT);
        String tool = ACTIONS.get(normalized);
        if (tool == null) {
            err.println("Unknown retro action '" + action + "'. Available actions: brief, list, record, resolve, promote.");
            err.flush();
            return 2;
        }
        Map<String, String> kv = parseKeyValues();
        if (live) {
            return ToolInvoker.invoke(factory, tool, options, buildLiveKeyValues(normalized, kv), false, out, err);
        }
        RetroStore store = RetroStore.open(workspace == null ? Path.of(".") : workspace);
        return dispatchLocal(normalized, store, kv, out, err);
    }

    private Integer dispatchLocal(
            String normalized,
            RetroStore store,
            Map<String, String> kv,
            PrintWriter out,
            PrintWriter err) {
        return switch (normalized) {
            case "brief" -> runBrief(store, kv, out);
            case "list" -> runList(store, kv, out);
            case "record" -> runRecord(store, kv, out, err);
            case "resolve" -> runUpdate(store, kv, true, out, err);
            case "promote" -> runUpdate(store, kv, false, out, err);
            default -> 2;
        };
    }

    private Integer runBrief(RetroStore store, Map<String, String> kv, PrintWriter out) {
        String effSurface = firstNonBlank(surface, kv.get("surface"));
        List<String> effFiles = effectiveFiles(kv);
        int limit = top == null || top <= 0 ? 3 : top;
        String brief = store.brief(effSurface, effFiles, limit);
        if (options.json()) {
            Map<String, Object> payload = Map.of(
                    "brief", brief,
                    "bytes", brief.getBytes(StandardCharsets.UTF_8).length);
            out.println(Json.MAPPER.writeValueAsString(payload));
            out.flush();
            return 0;
        }
        if (!brief.isEmpty()) {
            out.print(brief);
            if (!brief.endsWith("\n")) {
                out.println();
            }
            out.flush();
        }
        return 0;
    }

    private Integer runList(RetroStore store, Map<String, String> kv, PrintWriter out) {
        String effStatus = firstNonBlank(status, kv.getOrDefault("status", "active"));
        String effSurface = firstNonBlank(surface, kv.get("surface"));
        int limit = top == null || top <= 0 ? 20 : top;
        RetroModels.QueryResult res = store.query(new RetroModels.QueryFilter(
                effStatus, effSurface, effectiveFiles(kv), kv.getOrDefault("query", ""), includeEphemeral, limit));
        if (options.json()) {
            out.println(Json.MAPPER.writerWithDefaultPrettyPrinter().writeValueAsString(res));
        } else {
            for (RetroModels.RetroItem item : res.items()) {
                out.println(item.id() + " [" + item.status() + "|" + item.severity() + "|x"
                        + item.recurrenceCount() + "] " + item.surface() + "/" + item.causeCategory()
                        + " — " + item.title());
            }
        }
        out.flush();
        return 0;
    }

    private Integer runRecord(RetroStore store, Map<String, String> kv, PrintWriter out, PrintWriter err) {
        String effTitle = firstNonBlank(title, kv.get("title"));
        String effSig = firstNonBlank(signature, kv.get("signature"));
        if (effTitle.isBlank() && effSig.isBlank()) {
            err.println("retro record requires --title or --signature.");
            err.flush();
            return 2;
        }
        RetroModels.MutationResult result = store.record(new RetroModels.RecordRequest(
                effTitle.isBlank() ? effSig : effTitle,
                effSig,
                firstNonBlank(surface, kv.get("surface")),
                firstNonBlank(cause, kv.getOrDefault("causeCategory", kv.get("cause"))),
                firstNonBlank(severity, kv.get("severity")),
                firstNonBlank(runId, kv.get("runId")),
                firstNonBlank(detail, kv.get("detail")),
                firstNonBlank(testId, kv.get("testId")),
                effectiveFiles(kv),
                forcePromote));
        out.println(Json.MAPPER.writeValueAsString(result));
        out.flush();
        return "ok".equals(result.status()) ? 0 : 1;
    }

    private Integer runUpdate(
            RetroStore store, Map<String, String> kv, boolean resolveMode, PrintWriter out, PrintWriter err) {
        String targetId = resolveTargetId(kv);
        if (targetId.isBlank()) {
            err.println("retro " + (resolveMode ? "resolve" : "promote") + " requires an item ID (RETRO-<12hex>).");
            err.flush();
            return 2;
        }
        String noteText = firstNonBlank(detail, kv.getOrDefault("note", kv.get("detail")));
        RetroModels.MutationResult result = resolveMode
                ? store.resolve(targetId, noteText)
                : store.promote(targetId, noteText);
        if (!"ok".equals(result.status())) {
            err.println(result.message());
            err.flush();
            return 1;
        }
        out.println(Json.MAPPER.writeValueAsString(result));
        out.flush();
        return 0;
    }

    private List<String> buildLiveKeyValues(String normalized, Map<String, String> kv) {
        Map<String, String> merged = new LinkedHashMap<>(kv);
        List<String> effFiles = effectiveFiles(kv);
        if ("brief".equals(normalized) || "list".equals(normalized)) {
            merged.putIfAbsent("mode", "brief".equals(normalized) ? "brief" : "query");
            putIfPresent(merged, "surface", surface);
            putIfPresent(merged, "status", status);
            if (!effFiles.isEmpty()) {
                merged.put("files", Json.MAPPER.writeValueAsString(effFiles));
            }
            if (includeEphemeral) {
                merged.put("includeEphemeral", "true");
            }
            if (top != null && top > 0) {
                merged.put("limit", Integer.toString(top));
            }
        } else if ("record".equals(normalized)) {
            putIfPresent(merged, "title", title);
            putIfPresent(merged, "signature", signature);
            putIfPresent(merged, "surface", surface);
            putIfPresent(merged, "causeCategory", cause);
            putIfPresent(merged, "severity", severity);
            putIfPresent(merged, "runId", runId);
            putIfPresent(merged, "detail", detail);
            putIfPresent(merged, "testId", testId);
            if (!effFiles.isEmpty()) {
                merged.put("impactedFiles", Json.MAPPER.writeValueAsString(effFiles));
            }
            if (forcePromote) {
                merged.put("forcePromote", "true");
            }
        } else {
            merged.put("action", normalized);
            String targetId = resolveTargetId(kv);
            if (!targetId.isBlank()) {
                merged.put("id", targetId);
            }
            putIfPresent(merged, "status", status);
            putIfPresent(merged, "note", detail);
            putIfPresent(merged, "testId", testId);
            putIfPresent(merged, "runId", runId);
        }
        List<String> forwarded = new ArrayList<>(merged.size());
        merged.forEach((k, v) -> forwarded.add(k + "=" + v));
        return forwarded;
    }

    private static void putIfPresent(Map<String, String> target, String key, @Nullable String value) {
        if (value != null && !value.isBlank()) {
            target.put(key, value.trim());
        }
    }

    private Map<String, String> parseKeyValues() {
        Map<String, String> parsed = new LinkedHashMap<>();
        for (String arg : extraArgs) {
            int eq = arg.indexOf('=');
            if (eq > 0) {
                parsed.put(arg.substring(0, eq).trim(), arg.substring(eq + 1).trim());
            }
        }
        return parsed;
    }

    private String resolveTargetId(Map<String, String> kv) {
        String explicit = firstNonBlank(id, kv.get("id"));
        if (!explicit.isBlank()) {
            return explicit;
        }
        for (String arg : extraArgs) {
            if (arg.indexOf('=') < 0 && !arg.isBlank()) {
                return arg.trim();
            }
        }
        return "";
    }

    private List<String> effectiveFiles(Map<String, String> kv) {
        if (!files.isEmpty()) {
            return files;
        }
        String raw = kv.getOrDefault("files", "");
        if (raw.isBlank()) {
            return List.of();
        }
        List<String> items = new ArrayList<>();
        for (String part : raw.split(",", -1)) {
            if (!part.isBlank()) {
                items.add(part.trim());
            }
        }
        return items;
    }

    private static String firstNonBlank(@Nullable String primary, @Nullable String secondary) {
        if (primary != null && !primary.isBlank()) {
            return primary.trim();
        }
        return secondary == null ? "" : secondary.trim();
    }
}
