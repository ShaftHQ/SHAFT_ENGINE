package com.shaft.commandline.command;

import com.shaft.doctor.history.ErrorClusterModels;
import com.shaft.doctor.history.HealInsightModels;
import com.shaft.doctor.history.HealInsightsAggregator;
import com.shaft.doctor.history.UniqueErrorClusterer;
import picocli.CommandLine.Command;
import picocli.CommandLine.Model.CommandSpec;
import picocli.CommandLine.Option;
import picocli.CommandLine.Spec;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.ObjectMapper;
import tools.jackson.databind.SerializationFeature;
import tools.jackson.databind.json.JsonMapper;
import tools.jackson.databind.node.ArrayNode;
import tools.jackson.databind.node.ObjectNode;

import java.io.IOException;
import java.io.PrintWriter;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Optional;
import java.util.Set;
import java.util.concurrent.Callable;

/**
 * Offline failure and healed-locator triage over {@code execution-summary.json},
 * {@code allure-results}, and {@code shaft-heal} artifacts (no MCP daemon startup).
 */
@Command(mixinStandardHelpOptions = true,
        name = "triage",
        description = "Offline failure triage from execution-summary.json, allure-results, and healing history (no MCP session).")
public final class TriageCommand implements Callable<Integer> {

    private static final ObjectMapper JSON = JsonMapper.builder()
            .enable(SerializationFeature.INDENT_OUTPUT)
            .build();
    private static final List<Map.Entry<String, List<String>>> ERROR_CAUSE_RULES = List.of(
            Map.entry("LOCATOR_NOT_FOUND", List.of("nosuchelement", "unable to locate", "locator")),
            Map.entry("TIMEOUT_NETWORK_5XX", List.of("timeout", "timed out", "502", "503", "504", "429")),
            Map.entry("ASSERTION_MISMATCH", List.of("assert", "expected")),
            Map.entry("DRIVER_SESSION_CRASH", List.of("nosuchsession", "webdriverexception", "crash")));

    @Option(names = {"-d", "--dir", "--target"},
            description = "Target directory containing execution-summary.json, allure-results, or shaft-heal reports. Defaults to target.")
    private Path targetDir = Path.of("target");

    @Option(names = "--json",
            description = "Emit compact machine-readable JSON triage summary.")
    private boolean json;

    @Option(names = "--max-clusters",
            description = "Maximum ranked failure clusters to display.")
    private int maxClusters = 10;

    @Spec
    private CommandSpec spec = CommandSpec.create();

    @Override
    public Integer call() {
        if (maxClusters <= 0) {
            spec.commandLine().getErr().println("shaft-cli triage: --max-clusters must be positive.");
            spec.commandLine().getErr().flush();
            return 2;
        }
        Path base = (targetDir == null ? Path.of("target") : targetDir).toAbsolutePath().normalize();
        Optional<Path> summaryJsonPath = resolveSummaryJson(base);
        Optional<Path> allureResultsDir = resolveAllureResults(base);
        Optional<Path> doctorJsonPath = resolveDoctorJson(base);
        Optional<Path> healReportsDir = resolveExistingDir(base.resolve("shaft-heal").resolve("reports"), base.resolve("reports"));
        Optional<Path> healProposalsDir = resolveExistingDir(base.resolve("shaft-heal").resolve("proposals"), base.resolve("proposals"));

        Optional<JsonNode> summaryNode = summaryJsonPath.flatMap(TriageCommand::readJsonIfPresent);
        Optional<ErrorClusterModels.ClusterTable> clusters = allureResultsDir
                .map(dir -> UniqueErrorClusterer.cluster(dir, doctorJsonPath.orElse(base.resolve("doctor-report.json"))));
        Optional<HealInsightModels.HealInsightsTable> healTable = healReportsDir
                .map(reportsDir -> healProposalsDir
                        .map(pd -> HealInsightsAggregator.aggregate(reportsDir, pd))
                        .orElseGet(() -> HealInsightsAggregator.aggregate(reportsDir)));

        TriagePayload payload = buildPayload(base, summaryNode, clusters, healTable, maxClusters);
        PrintWriter out = spec.commandLine().getOut();
        if (json) {
            out.println(toJson(payload));
        } else {
            out.println(toHumanText(payload));
        }
        out.flush();
        return "FAIL".equals(payload.status) ? 1 : 0;
    }

    private static TriagePayload buildPayload(
            Path base,
            Optional<JsonNode> summaryNode,
            Optional<ErrorClusterModels.ClusterTable> clusters,
            Optional<HealInsightModels.HealInsightsTable> healTable,
            int maxClusters) {
        TriageAccumulator acc = new TriageAccumulator();
        summaryNode.ifPresent(node -> collectFromSummary(node, acc));
        clusters.ifPresent(table -> collectFromAllure(table, acc));
        healTable.ifPresent(table -> collectFromHeals(table, acc));
        List<TriageCluster> ranked = rankClusters(acc.clusterAcc, maxClusters);
        String status = resolvePayloadStatus(summaryNode, clusters, acc, ranked);
        String batchRerun = formatBatchRerun(base, acc.rerunSelectors);
        return new TriagePayload(base.toString(), status, acc.total, acc.passed, acc.failed, acc.skipped, acc.healedCount, ranked, acc.healedProposals, batchRerun);
    }

    static String formatBatchRerun(Path base, Set<String> selectors) {
        if (selectors.isEmpty()) {
            return "";
        }
        boolean win = System.getProperty("os.name", "").toLowerCase(Locale.ROOT).contains("win");
        for (Path cur = base; cur != null && cur.getNameCount() >= Math.max(1, base.getNameCount() - 2); cur = cur.getParent()) {
            if (Files.isRegularFile(cur.resolve("pom.xml"))) {
                String mvn = Files.isRegularFile(cur.resolve("mvnw")) ? (win ? "mvnw.cmd" : "./mvnw") : "mvn";
                return mvn + " test -Dtest=" + String.join(",", selectors);
            }
            if (Files.isRegularFile(cur.resolve("build.gradle")) || Files.isRegularFile(cur.resolve("build.gradle.kts"))
                    || Files.isRegularFile(cur.resolve("gradlew"))) {
                String gr = Files.isRegularFile(cur.resolve("gradlew")) ? (win ? "gradlew.bat" : "./gradlew") : "gradle";
                StringBuilder sb = new StringBuilder(gr).append(" test");
                selectors.forEach(s -> sb.append(" --tests ").append(s.replace('#', '.')));
                return sb.toString();
            }
        }
        return "mvn test -Dtest=" + String.join(",", selectors);
    }

    private static void collectFromSummary(JsonNode summaryNode, TriageAccumulator acc) {
        if (!summaryNode.isObject()) {
            return;
        }
        JsonNode sum = summaryNode.path("summary");
        acc.total = sum.path("total").asInt(0);
        acc.passed = sum.path("passed").asInt(0);
        acc.failed = sum.path("failed").asInt(0);
        acc.skipped = sum.path("skipped").asInt(0);
        acc.healedCount = sum.path("healedCount").asInt(0);
        summaryNode.path("cases").forEach(c -> recordSummaryFailure(c, acc));
        summaryNode.path("healedLocators").forEach(h -> acc.healedProposals.add(new HealedProposal(
                h.path("sourceLocation").asText(""),
                h.path("originalLocator").asText(""),
                h.path("healedLocator").asText(""),
                h.path("confidence").asDouble(-1),
                h.path("javaPatchDiff").asText(""))));
    }

    private static void recordSummaryFailure(JsonNode c, TriageAccumulator acc) {
        if (!"FAILED".equalsIgnoreCase(c.path("status").asText())) {
            return;
        }
        String cause = nonBlankOrDefault(c.path("doctorCauseCategory").asText(), "UNKNOWN");
        String headline = c.path("failureHeadline").asText("");
        String selector = formatSelector(c.path("className").asText(""), c.path("methodName").asText(""), c.path("displayName").asText(""));
        ClusterAcc cluster = acc.clusterAcc.computeIfAbsent(cause + "::" + normalizeKey(headline), ignored -> new ClusterAcc(cause, headline));
        if (!selector.isBlank()) {
            acc.rerunSelectors.add(selector);
            cluster.tests.add(selector);
        }
    }

    private static void collectFromAllure(ErrorClusterModels.ClusterTable clusters, TriageAccumulator acc) {
        if (clusters.empty() || !acc.clusterAcc.isEmpty()) {
            return;
        }
        for (ErrorClusterModels.ErrorCluster cluster : clusters.clusters()) {
            String cause = classifyError(cluster.displayError());
            ClusterAcc group = acc.clusterAcc.computeIfAbsent(cluster.signatureKey(), ignored -> new ClusterAcc(cause, cluster.displayError()));
            cluster.impactedTests().stream()
                    .map(ErrorClusterModels.ImpactedTest::name)
                    .filter(name -> !name.isBlank())
                    .forEach(testName -> {
                        group.tests.add(testName);
                        acc.rerunSelectors.add(testName);
                    });
        }
        acc.failed = acc.failed == 0 ? clusters.impactedTestCount() : acc.failed;
        acc.total = Math.max(acc.total, acc.failed);
    }

    private static void collectFromHeals(HealInsightModels.HealInsightsTable healTable, TriageAccumulator acc) {
        if (healTable.empty()) {
            return;
        }
        for (HealInsightModels.HealInsight insight : healTable.insights()) {
            if (!"RECOVERED".equalsIgnoreCase(insight.status()) || insight.proposedLocator().isBlank()) {
                continue;
            }
            boolean alreadyTracked = acc.healedProposals.stream()
                    .anyMatch(p -> p.original.equals(insight.originalLocator()) && p.healed.equals(insight.proposedLocator()));
            if (!alreadyTracked) {
                acc.healedProposals.add(new HealedProposal(
                        insight.attemptId(),
                        insight.originalLocator(),
                        insight.proposedLocator(),
                        insight.confidence(),
                        "- " + insight.originalLocator() + "\n+ " + insight.proposedLocator()));
            }
        }
        acc.healedCount = acc.healedCount == 0 ? acc.healedProposals.size() : acc.healedCount;
    }

    private static List<TriageCluster> rankClusters(Map<String, ClusterAcc> clusterAcc, int maxClusters) {
        return clusterAcc.values().stream()
                .map(acc -> new TriageCluster(
                        acc.cause,
                        truncate(acc.headline, 120),
                        acc.tests.size(),
                        acc.tests.stream().limit(5).toList(),
                        remediationFor(acc.cause)))
                .sorted((a, b) -> Integer.compare(b.impactedCount, a.impactedCount))
                .limit(maxClusters)
                .toList();
    }

    private static String resolvePayloadStatus(
            Optional<JsonNode> summaryNode,
            Optional<ErrorClusterModels.ClusterTable> clusters,
            TriageAccumulator acc,
            List<TriageCluster> ranked) {
        if (summaryNode.isEmpty()
                && clusters.map(ErrorClusterModels.ClusterTable::empty).orElse(true)
                && acc.healedProposals.isEmpty()) {
            return "NO_DATA";
        }
        return (acc.failed > 0 || !ranked.isEmpty()) ? "FAIL" : "PASS";
    }

    private static final class TriageAccumulator {
        int total;
        int passed;
        int failed;
        int skipped;
        int healedCount;
        final Map<String, ClusterAcc> clusterAcc = new LinkedHashMap<>();
        final Set<String> rerunSelectors = new LinkedHashSet<>();
        final List<HealedProposal> healedProposals = new ArrayList<>();
    }

    private static String toJson(TriagePayload p) {
        ObjectNode root = JSON.createObjectNode();
        root.put("status", p.status);
        root.put("target", p.target);
        ObjectNode counts = root.putObject("counts");
        counts.put("total", p.total);
        counts.put("passed", p.passed);
        counts.put("failed", p.failed);
        counts.put("skipped", p.skipped);
        counts.put("healed", p.healed);

        ArrayNode clustersNode = root.putArray("clusters");
        for (TriageCluster c : p.clusters) {
            ObjectNode cn = clustersNode.addObject();
            cn.put("cause", c.cause);
            cn.put("impacted", c.impactedCount);
            cn.put("headline", c.headline);
            cn.put("remediation", c.remediation);
            ArrayNode tests = cn.putArray("tests");
            c.tests.forEach(tests::add);
        }

        ArrayNode healsNode = root.putArray("healedLocators");
        for (HealedProposal h : p.healedProposals) {
            ObjectNode hn = healsNode.addObject();
            hn.put("site", h.site);
            hn.put("original", h.original);
            hn.put("healed", h.healed);
            hn.put("confidence", h.confidence);
            hn.put("javaPatchDiff", h.patch);
        }

        root.put("batchRerun", p.batchRerun);
        return root.toPrettyString();
    }

    private static String toHumanText(TriagePayload p) {
        StringBuilder sb = new StringBuilder();
        sb.append("SHAFT Triage [").append(p.status).append("] target=").append(p.target).append(System.lineSeparator());
        sb.append("Counts: total=").append(p.total)
                .append(" passed=").append(p.passed)
                .append(" failed=").append(p.failed)
                .append(" skipped=").append(p.skipped)
                .append(" healed=").append(p.healed)
                .append(System.lineSeparator());
        if (!p.clusters.isEmpty()) {
            sb.append(System.lineSeparator()).append("Failure Clusters:").append(System.lineSeparator());
            for (TriageCluster c : p.clusters) {
                sb.append("  - [").append(c.cause).append("] (").append(c.impactedCount).append(" test(s)): ")
                        .append(c.headline).append(System.lineSeparator())
                        .append("    Tests: ").append(String.join(", ", c.tests)).append(System.lineSeparator())
                        .append("    Fix:   ").append(c.remediation).append(System.lineSeparator());
            }
        }
        if (!p.healedProposals.isEmpty()) {
            sb.append(System.lineSeparator()).append("Healed Locators (Action Recommended):").append(System.lineSeparator());
            for (HealedProposal h : p.healedProposals) {
                sb.append("  - ").append(h.site.isBlank() ? "locator" : h.site)
                        .append(": ").append(h.original).append(" -> ").append(h.healed).append(System.lineSeparator());
                if (!h.patch.isBlank()) {
                    h.patch.lines().forEach(line -> sb.append("      ").append(line).append(System.lineSeparator()));
                }
            }
        }
        if (!p.batchRerun.isBlank()) {
            sb.append(System.lineSeparator()).append("Batch Rerun: ").append(p.batchRerun);
        } else if ("NO_DATA".equals(p.status)) {
            sb.append("No execution-summary.json, allure-results, or shaft-heal reports found under target.");
        }
        return sb.toString();
    }

    private static Optional<Path> resolveSummaryJson(Path base) {
        List<Path> candidates = List.of(
                base.resolve("executionSummaryReport").resolve("execution-summary.json"),
                base.resolve("execution-summary.json"),
                base.resolve("execution-summary").resolve("execution-summary.json"));
        for (Path p : candidates) {
            if (Files.isRegularFile(p)) {
                return Optional.of(p);
            }
        }
        return Optional.empty();
    }

    private static Optional<Path> resolveAllureResults(Path base) {
        return resolveExistingDir(base.resolve("allure-results"), base.resolve("allureResults"));
    }

    private static Optional<Path> resolveDoctorJson(Path base) {
        Path p = base.resolve("doctor-report.json");
        return Files.isRegularFile(p) ? Optional.of(p) : Optional.empty();
    }

    private static Optional<Path> resolveExistingDir(Path primary, Path fallback) {
        if (Files.isDirectory(primary)) {
            return Optional.of(primary);
        }
        return Files.isDirectory(fallback) ? Optional.of(fallback) : Optional.empty();
    }

    private static Optional<JsonNode> readJsonIfPresent(Path file) {
        if (!Files.isRegularFile(file)) {
            return Optional.empty();
        }
        try {
            return Optional.ofNullable(JSON.readTree(Files.readString(file, StandardCharsets.UTF_8)));
        } catch (IOException | RuntimeException ignored) {
            return Optional.empty();
        }
    }

    private static String classifyError(String error) {
        String lower = error == null ? "" : error.toLowerCase(Locale.ROOT);
        for (Map.Entry<String, List<String>> rule : ERROR_CAUSE_RULES) {
            if (rule.getValue().stream().anyMatch(lower::contains)) {
                return rule.getKey();
            }
        }
        return "UNKNOWN";
    }

    private static String remediationFor(String cause) {
        return switch (cause) {
            case "LOCATOR_NOT_FOUND" -> "Inspect locator uniqueness/visibility or apply healed locator proposal.";
            case "TIMEOUT_NETWORK_5XX" -> "Check service availability / transient 5xx retries or increase wait threshold.";
            case "ASSERTION_MISMATCH" -> "Compare expected vs actual payload in execution-summary.json.";
            case "DRIVER_SESSION_CRASH" -> "Check headless browser/driver lifecycle and memory limits.";
            case "ENVIRONMENT_CONFIG" -> "Verify SHAFT properties, base URL, and credentials.";
            default -> "Inspect failure trace or run the focused batch rerun command.";
        };
    }

    private static String formatSelector(String className, String methodName, String displayName) {
        String c = className == null ? "" : className.trim();
        String m = methodName == null ? "" : methodName.trim();
        if (!c.isBlank() && !m.isBlank() && !m.contains(" ")) {
            return c + "#" + m;
        }
        if (!c.isBlank()) {
            return c;
        }
        return displayName == null ? "" : displayName.trim();
    }

    private static String normalizeKey(String headline) {
        return headline == null ? "" : headline.replaceAll("\\s+", " ").trim().toLowerCase(Locale.ROOT);
    }

    private static String nonBlankOrDefault(String value, String fallback) {
        return value == null || value.isBlank() ? fallback : value;
    }

    private static String truncate(String value, int maxLen) {
        if (value == null || value.length() <= maxLen) {
            return value == null ? "" : value;
        }
        return value.substring(0, Math.max(0, maxLen - 3)) + "...";
    }

    private static final class ClusterAcc {
        final String cause;
        final String headline;
        final List<String> tests = new ArrayList<>();

        ClusterAcc(String cause, String headline) {
            this.cause = cause;
            this.headline = headline == null ? "" : headline;
        }
    }

    private record TriageCluster(String cause, String headline, int impactedCount, List<String> tests, String remediation) {}

    private record HealedProposal(String site, String original, String healed, double confidence, String patch) {}

    private record TriagePayload(
            String target,
            String status,
            int total,
            int passed,
            int failed,
            int skipped,
            int healed,
            List<TriageCluster> clusters,
            List<HealedProposal> healedProposals,
            String batchRerun) {}
}
