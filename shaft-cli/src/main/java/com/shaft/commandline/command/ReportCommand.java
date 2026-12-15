package com.shaft.commandline.command;

import com.shaft.commandline.runtime.ConnectionFactory;
import com.shaft.commandline.runtime.McpConnector;
import com.shaft.commandline.runtime.ToolInvoker;
import com.shaft.commandline.runtime.ToolOptions;
import com.shaft.commandline.util.Json;
import com.shaft.driver.SHAFT;
import com.shaft.tools.io.AllureBatchReportHelper;
import org.jspecify.annotations.Nullable;
import picocli.CommandLine.Command;
import picocli.CommandLine.Mixin;
import picocli.CommandLine.Model.CommandSpec;
import picocli.CommandLine.Option;
import picocli.CommandLine.Parameters;
import picocli.CommandLine.Spec;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Optional;
import java.util.concurrent.Callable;
import java.util.function.Function;

/**
 * Curated Reporting-stage shortcuts. Most actions alias MCP {@code report_*} tools
 * (issues #5967 / S3-01, #5968 / S3-02, #5969 / S3-03, #5972 / S3-06, #5974 / S3-08, #5975 / S3-09).
 * {@code generate} rebuilds the Allure report locally from an existing results directory (#7837).
 * It runs inside this process via {@link com.shaft.driver.SHAFT.Report#generateAllureReport}.
 * A launcher that starts a new JVM for that call must use {@link com.shaft.tools.io.AllureReportLaunch}:
 * JDK major at least the SHAFT class file (25), Maven {@code -o} only when {@code shaft-engine} is
 * already in the local repository, a hard stop when {@code com/shaft/driver/SHAFT.class} is absent,
 * and {@code -cp} passed through a {@code java @argfile}.
 */
@Command(mixinStandardHelpOptions = true,
        name = "report",
        description = "Reporting shortcuts: generate, merge, clean, open, summary, history, flake, tags, clusters, heal, mute, unmute, mutes. "
                + "generate rebuilds the single-file Allure report from an existing results directory "
                + "inside this shaded jar, so Windows does not put the test classpath on the java command line.")
public final class ReportCommand implements Callable<Integer> {

    private static final Map<String, String> ACTIONS = Map.ofEntries(
            Map.entry("merge", "report_merge_shards"),
            Map.entry("clean", "report_clean"),
            Map.entry("open", "report_open"),
            Map.entry("summary", "report_summary"),
            Map.entry("history", "report_history"),
            Map.entry("flake", "report_flake"),
            Map.entry("tags", "report_smart_tags"),
            Map.entry("clusters", "report_clusters"),
            Map.entry("heal", "report_heal"),
            Map.entry("mute", "report_mute"),
            Map.entry("unmute", "report_mute"),
            Map.entry("mutes", "report_mute"));

    @Parameters(index = "0", paramLabel = "ACTION",
            description = "generate, merge, clean, open, summary, history, flake, tags, clusters, heal, mute, unmute, mutes")
    private String action = "";

    @Parameters(index = "1..*", paramLabel = "key=value",
            description = "Arguments as key=value pairs, e.g. historyPath=target/history.jsonl or results=target/allure-results.")
    private List<String> keyValues = new ArrayList<>();

    @Option(names = "--results",
            description = "Existing allure-results directory for generate. The report is written beside it.")
    private @Nullable Path results;

    @Option(names = "--single-file",
            description = "Force allure.singleFile=true for generate. The default SHAFT report is already one HTML file.")
    private boolean singleFile;

    @Option(names = "--no-open",
            description = "Disable automatic browser launch after generating an HTML report.")
    private boolean noOpen;

    @Option(names = "--results-dirs",
            split = ",",
            description = "Multiple allure-results directories to merge cleanly before generating one report.")
    private @Nullable List<Path> resultsDirs;

    @Option(names = "--digest-output",
            description = "Optional output file path for a zero-secret Markdown batch digest.")
    private @Nullable Path digestOutput;

    @Option(names = "--output",
            description = "Merged output directory for report merge or batch generate.")
    private @Nullable Path outputDirectory;

    @Mixin
    private ToolOptions options = new ToolOptions();

    @SuppressWarnings("NullAway.Init")
    @Spec
    private CommandSpec spec;

    private final McpConnector factory;

    /** Uses the real connection factory. */
    public ReportCommand() {
        this(new ConnectionFactory());
    }

    /** @param factory the connection factory */
    public ReportCommand(McpConnector factory) {
        this.factory = factory;
    }

    @Override
    public Integer call() {
        String normalized = normalizedAction();
        if ("generate".equals(normalized)) {
            return generateFromResults();
        }
        if ("clean".equals(normalized)) {
            return cleanReportDirectories();
        }
        String tool = AliasSupport.resolve(ACTIONS, action, "report", spec.commandLine().getErr());
        if (tool == null) {
            return 2;
        }
        List<String> args = new ArrayList<>(keyValues);
        if ("merge".equals(normalized)) {
            appendMergeArgs(args);
        }
        if ("mute".equals(normalized) || "unmute".equals(normalized) || "mutes".equals(normalized)) {
            prependMuteAction(normalized, args);
        }
        return ToolInvoker.invoke(factory, tool, options, args, false,
                spec.commandLine().getOut(), spec.commandLine().getErr());
    }

    private void appendMergeArgs(List<String> args) {
        List<String> shards = keyValues.stream().filter(s -> !s.contains("=")).toList();
        if (!shards.isEmpty() && args.stream().noneMatch(s -> s.startsWith("shardBlobPaths="))) {
            args.removeAll(shards);
            args.add("shardBlobPaths=" + Json.MAPPER.writeValueAsString(shards));
        }
        if (outputDirectory != null && args.stream().noneMatch(s -> s.startsWith("outputDirectory="))) {
            args.add("outputDirectory=" + outputDirectory);
        }
    }

    private static void prependMuteAction(String normalized, List<String> args) {
        String muteAction = "mutes".equals(normalized) ? "list" : normalized;
        if (args.stream().noneMatch(v -> v != null && v.startsWith("action="))) {
            args.add(0, "action=" + muteAction);
        }
    }

    private int cleanReportDirectories() {
        List<Path> targets = resultsDirectory()
                .map(List::of)
                .orElseGet(() -> List.of(
                        Path.of("allure-results"),
                        Path.of("target", "allure-results"),
                        Path.of("target", "shaft-merged-report"),
                        Path.of("allure-report")));
        List<String> removed = new ArrayList<>();
        for (Path target : targets) {
            if (Files.exists(target)) {
                deleteRecursively(target);
                removed.add(target.toString());
            }
        }
        spec.commandLine().getOut().println(Json.MAPPER.writeValueAsString(
                Map.of("action", "clean", "removed", removed)));
        return 0;
    }

    private static void deleteRecursively(Path root) {
        try (var walk = Files.walk(root)) {
            walk.sorted(Comparator.reverseOrder()).forEach(p -> {
                try {
                    Files.deleteIfExists(p);
                } catch (IOException ignored) {
                    // Best-effort cleanup of stale report files.
                }
            });
        } catch (IOException ignored) {
            // Unreadable path ignored during report cleanup.
        }
    }

    private String normalizedAction() {
        return action.trim().toLowerCase(Locale.ROOT);
    }

    /**
     * Resolves the results directory for {@code report generate} from {@code --results}
     * or a {@code results=} / {@code resultsDirectory=} argument.
     *
     * @return the directory, or empty when the caller did not name one
     */
    Optional<Path> resultsDirectory() {
        if (results != null) {
            return Optional.of(results);
        }
        for (String entry : keyValues) {
            int separator = entry.indexOf('=');
            if (separator <= 0) {
                continue;
            }
            String key = entry.substring(0, separator).trim();
            if (!"results".equals(key) && !"resultsDirectory".equals(key)) {
                continue;
            }
            String value = entry.substring(separator + 1).trim();
            if (value.isEmpty()) {
                continue;
            }
            return Optional.of(Path.of(value));
        }
        return Optional.empty();
    }

    private int generateFromResults() {
        return generateFromResults(SHAFT.Report::generateAllureReport);
    }

    int generateFromResults(Function<Path, Path> generator) {
        if (singleFile) {
            System.setProperty("allure.singleFile", "true");
        }
        String previousAutoOpen = System.getProperty("allure.automaticallyOpen");
        if (noOpen) {
            System.setProperty("allure.automaticallyOpen", "false");
        }
        try {
            if (resultsDirs != null && !resultsDirs.isEmpty()) {
                AllureBatchReportHelper.BatchReportResult batch = AllureBatchReportHelper.generateFromDirs(
                        resultsDirs, outputDirectory, generator);
                writeDigestIfRequested(batch.stages());
                spec.commandLine().getOut().println(batch.reportFile());
                return 0;
            }
            Optional<Path> directory = resultsDirectory();
            if (directory.isEmpty()) {
                spec.commandLine().getErr().println(
                        "report generate requires --results <allure-results-directory> (or --results-dirs)");
                return 2;
            }
            Path report = generator.apply(directory.get());
            spec.commandLine().getOut().println(report.toAbsolutePath().normalize());
            return 0;
        } catch (IllegalArgumentException | IllegalStateException failure) {
            spec.commandLine().getErr().println(failure.getMessage());
            return 1;
        } catch (IOException ioFailure) {
            spec.commandLine().getErr().println(ioFailure.getMessage());
            return 1;
        } finally {
            if (noOpen) {
                if (previousAutoOpen == null) {
                    System.clearProperty("allure.automaticallyOpen");
                } else {
                    System.setProperty("allure.automaticallyOpen", previousAutoOpen);
                }
            }
        }
    }

    private void writeDigestIfRequested(List<AllureBatchReportHelper.StageOutcome> stages) throws IOException {
        if (digestOutput == null) {
            return;
        }
        Path target = digestOutput.toAbsolutePath().normalize();
        Path parent = target.getParent();
        if (parent != null) {
            Files.createDirectories(parent);
        }
        Files.writeString(target, AllureBatchReportHelper.renderMarkdownDigest(stages), StandardCharsets.UTF_8);
    }
}
