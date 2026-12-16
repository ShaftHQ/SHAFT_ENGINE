package com.shaft.dashboard.ci;

import java.util.List;
import java.util.Map;

/**
 * Generates GitHub Actions workflow YAML ({@code .github/workflows/shaft-pipeline-<id>.yml})
 * with commit-SHA pinned actions and {@code ${{ secrets.* }}} references only.
 */
public final class GitHubActionsExporter implements CiExporter {

    private static final String CHECKOUT_ACTION = "actions/checkout@3d3c42e5aac5ba805825da76410c181273ba90b1 # v7.0.1";
    private static final String SETUP_JAVA_ACTION = "actions/setup-java@be666c2fcd27ec809703dec50e50919fdc7facc7 # v5.2.0";
    private static final String UPLOAD_ARTIFACT_ACTION =
            "actions/upload-artifact@bbbca2ddaa5d8feaa63e36b76fdaad77386f024f # v7.0.0";

    /** Creates a GitHub Actions workflow exporter. */
    public GitHubActionsExporter() {
    }

    @Override
    public String id() {
        return "github";
    }

    @Override
    public String displayName() {
        return "GitHub Actions";
    }

    @Override
    public ExportResult export(ExportRequest request) {
        String cleanId = CiExportSupport.safeId(request.pipelineId());
        String name = CiExportSupport.pipelineName(request.pipeline(), cleanId);
        String cron = CiExportSupport.cronExpression(request.pipeline());
        String buildTool = CiExportSupport.detectBuildTool(request);
        String cmd = CiExportSupport.buildCiCommand(request, buildTool);
        String runner = CiExportSupport.runnerVmImage(CiExportSupport.targetPlatform(request.pipeline()));
        List<String> secretVars = CiExportSupport.safeEnvVarKeys(request.secretKeys());

        StringBuilder sb = new StringBuilder();
        sb.append("name: ").append(CiExportSupport.yamlSingleQuote("SHAFT Pipeline: " + name)).append('\n');
        sb.append("on:\n");
        sb.append("  schedule:\n");
        sb.append("    - cron: ").append(CiExportSupport.yamlSingleQuote(cron)).append('\n');
        sb.append("  workflow_dispatch:\n");
        sb.append("permissions:\n");
        sb.append("  contents: read\n");
        sb.append("jobs:\n");
        sb.append("  shaft-tests:\n");
        sb.append("    runs-on: ").append(runner).append('\n');
        sb.append("    steps:\n");
        sb.append("      - name: Checkout repository\n");
        sb.append("        uses: ").append(CHECKOUT_ACTION).append('\n');
        sb.append("      - name: Set up JDK 25\n");
        sb.append("        uses: ").append(SETUP_JAVA_ACTION).append('\n');
        sb.append("        with:\n");
        sb.append("          distribution: temurin\n");
        sb.append("          java-version: '25'\n");
        sb.append("          cache: ").append("gradle".equals(buildTool) ? "gradle" : "maven").append('\n');
        sb.append("      - name: Run SHAFT tests\n");
        sb.append("        env:\n");
        if (secretVars.isEmpty()) {
            sb.append("          SHAFT_SECRETS_KEY: ${{ secrets.SHAFT_SECRETS_KEY }}\n");
        } else {
            for (String key : secretVars) {
                sb.append("          ").append(key).append(": ${{ secrets.").append(key).append(" }}\n");
            }
        }
        sb.append("        run: ").append(CiExportSupport.yamlSingleQuote(cmd)).append('\n');
        sb.append("      - name: Upload Allure results and report\n");
        sb.append("        if: always()\n");
        sb.append("        uses: ").append(UPLOAD_ARTIFACT_ACTION).append('\n');
        sb.append("        with:\n");
        sb.append("          name: ").append(CiExportSupport.yamlSingleQuote("shaft-allure-" + cleanId)).append('\n');
        sb.append("          path: |\n");
        sb.append("            allure-results/\n");
        sb.append("            target/allure-report/\n");
        sb.append("          if-no-files-found: ignore\n");

        String content = sb.toString();
        CiExportSupport.assertValidYaml(content, displayName());
        return new ExportResult(
                id(),
                ".github/workflows/shaft-pipeline-" + cleanId + ".yml",
                content,
                List.of(
                        "YAML syntax verified with SnakeYAML SafeConstructor",
                        "All GitHub Actions pinned to immutable 40-hex commit SHAs",
                        "All secrets referenced strictly via ${{ secrets.* }} (zero literal secrets)"),
                Map.of("buildTool", buildTool, "cronExpression", cron, "runner", runner));
    }
}
