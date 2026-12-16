package com.shaft.dashboard.ci;

import java.util.List;
import java.util.Map;

/**
 * Generates GitLab CI pipeline YAML ({@code .gitlab-ci-shaft-<id>.yml})
 * referencing GitLab CI/CD variables ({@code $VAR}) only with zero literal secrets.
 */
public final class GitLabCiExporter implements CiExporter {

    /** Creates a GitLab CI exporter. */
    public GitLabCiExporter() {
    }

    @Override
    public String id() {
        return "gitlab";
    }

    @Override
    public String displayName() {
        return "GitLab CI";
    }

    @Override
    public ExportResult export(ExportRequest request) {
        String cleanId = CiExportSupport.safeId(request.pipelineId());
        String jobName = ("shaft_" + cleanId).replace('-', '_');
        String cron = CiExportSupport.cronExpression(request.pipeline());
        String buildTool = CiExportSupport.detectBuildTool(request);
        String cmd = CiExportSupport.buildCiCommand(request, buildTool);
        List<String> secretVars = CiExportSupport.safeEnvVarKeys(request.secretKeys());

        StringBuilder sb = new StringBuilder();
        sb.append("stages:\n");
        sb.append("  - test\n\n");
        sb.append(jobName).append(":\n");
        sb.append("  stage: test\n");
        sb.append("  image: eclipse-temurin:25-jdk\n");
        sb.append("  rules:\n");
        sb.append("    - if: '$CI_PIPELINE_SOURCE == \"schedule\"'\n");
        sb.append("    - if: '$CI_PIPELINE_SOURCE == \"web\"'\n");
        sb.append("  variables:\n");
        sb.append("    SHAFT_PIPELINE_CRON: ").append(CiExportSupport.yamlSingleQuote(cron)).append('\n');
        if (secretVars.isEmpty()) {
            sb.append("    SHAFT_SECRETS_REF: '$SHAFT_SECRETS_KEY'\n");
        } else {
            for (String key : secretVars) {
                sb.append("    ").append(key).append("_REF: ").append(CiExportSupport.yamlSingleQuote("$" + key))
                        .append('\n');
            }
        }
        sb.append("  script:\n");
        sb.append("    - ").append(CiExportSupport.yamlSingleQuote(cmd)).append('\n');
        sb.append("  artifacts:\n");
        sb.append("    when: always\n");
        sb.append("    paths:\n");
        sb.append("      - allure-results/\n");
        sb.append("      - target/allure-report/\n");
        sb.append("    expire_in: 14 days\n");

        String content = sb.toString();
        CiExportSupport.assertValidYaml(content, displayName());
        return new ExportResult(
                id(),
                ".gitlab-ci-shaft-" + cleanId + ".yml",
                content,
                List.of(
                        "YAML syntax verified with SnakeYAML SafeConstructor",
                        "Secrets referenced strictly via GitLab CI/CD $VAR variables (zero literal secrets)"),
                Map.of("buildTool", buildTool, "cronExpression", cron, "jobName", jobName));
    }
}
