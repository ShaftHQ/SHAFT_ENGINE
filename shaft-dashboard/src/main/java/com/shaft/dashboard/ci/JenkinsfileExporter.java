package com.shaft.dashboard.ci;

import java.util.List;
import java.util.Locale;
import java.util.Map;

/**
 * Generates Declarative Jenkinsfile pipelines ({@code Jenkinsfile.shaft-<id>})
 * using Jenkins {@code credentials(...)} bindings only with zero literal secrets.
 */
public final class JenkinsfileExporter implements CiExporter {

    /** Creates a Jenkinsfile exporter. */
    public JenkinsfileExporter() {
    }

    @Override
    public String id() {
        return "jenkins";
    }

    @Override
    public String displayName() {
        return "Jenkinsfile (Declarative)";
    }

    @Override
    public ExportResult export(ExportRequest request) {
        String cleanId = CiExportSupport.safeId(request.pipelineId());
        String cron = CiExportSupport.cronExpression(request.pipeline());
        String buildTool = CiExportSupport.detectBuildTool(request);
        String cmd = CiExportSupport.buildCiCommand(request, buildTool);
        List<String> secretVars = CiExportSupport.safeEnvVarKeys(request.secretKeys());
        boolean windowsPlatform = "desktop".equals(CiExportSupport.targetPlatform(request.pipeline()));

        StringBuilder sb = new StringBuilder();
        sb.append("pipeline {\n");
        sb.append("    agent any\n");
        sb.append("    triggers {\n");
        sb.append("        cron(").append(CiExportSupport.jenkinsSingleQuote(cron)).append(")\n");
        sb.append("    }\n");
        sb.append("    environment {\n");
        if (secretVars.isEmpty()) {
            sb.append("        SHAFT_SECRETS_KEY = credentials('shaft-dashboard-secrets')\n");
        } else {
            for (String key : secretVars) {
                String credId = "shaft-" + key.toLowerCase(Locale.ROOT).replace('_', '-');
                sb.append("        ").append(key).append(" = credentials(")
                        .append(CiExportSupport.jenkinsSingleQuote(credId)).append(")\n");
            }
        }
        sb.append("    }\n");
        sb.append("    stages {\n");
        sb.append("        stage('SHAFT Test Execution') {\n");
        sb.append("            steps {\n");
        if (windowsPlatform) {
            sb.append("                bat ").append(CiExportSupport.jenkinsSingleQuote(cmd)).append('\n');
        } else {
            sb.append("                sh ").append(CiExportSupport.jenkinsSingleQuote(cmd)).append('\n');
        }
        sb.append("            }\n");
        sb.append("        }\n");
        sb.append("    }\n");
        sb.append("    post {\n");
        sb.append("        always {\n");
        sb.append("            archiveArtifacts artifacts: 'allure-results/**,target/allure-report/**', ")
                .append("allowEmptyArchive: true\n");
        sb.append("        }\n");
        sb.append("    }\n");
        sb.append("}\n");

        String content = sb.toString();
        verifyBalancedDeclarativeBlocks(content);
        return new ExportResult(
                id(),
                "Jenkinsfile.shaft-" + cleanId,
                content,
                List.of(
                        "Declarative pipeline braces and blocks verified",
                        "Secrets bound strictly via Jenkins credentials(...) helper"),
                Map.of("buildTool", buildTool, "cronExpression", cron));
    }

    private static final List<String> REQUIRED_BLOCK_MARKERS =
            List.of("pipeline {", "stages {", "stage(", "steps {");

    /** Verifies that declarative Jenkinsfile braces and required blocks are balanced. */
    public static void verifyBalancedDeclarativeBlocks(String jenkinsfile) {
        verifyRequiredBlockMarkers(jenkinsfile);
        int depth = 0;
        boolean inSingle = false;
        for (int i = 0; i < jenkinsfile.length(); i++) {
            if (isUnescapedSingleQuote(jenkinsfile, i)) {
                inSingle = !inSingle;
            } else if (!inSingle) {
                depth = adjustBraceDepth(depth, jenkinsfile.charAt(i));
            }
        }
        if (depth != 0 || inSingle) {
            throw new IllegalStateException("Unbalanced braces or quotes in Jenkinsfile");
        }
    }

    private static void verifyRequiredBlockMarkers(String jenkinsfile) {
        for (String marker : REQUIRED_BLOCK_MARKERS) {
            if (!jenkinsfile.contains(marker)) {
                throw new IllegalStateException("Jenkinsfile missing required declarative pipeline blocks");
            }
        }
    }

    private static boolean isUnescapedSingleQuote(String jenkinsfile, int index) {
        return jenkinsfile.charAt(index) == '\'' && (index == 0 || jenkinsfile.charAt(index - 1) != '\\');
    }

    private static int adjustBraceDepth(int depth, char c) {
        if (c == '{') {
            return depth + 1;
        }
        if (c == '}') {
            int next = depth - 1;
            if (next < 0) {
                throw new IllegalStateException("Unbalanced closing brace in Jenkinsfile");
            }
            return next;
        }
        return depth;
    }
}
