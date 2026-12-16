package com.shaft.dashboard.ci;

import java.util.List;
import java.util.Map;

/**
 * Generates Azure DevOps Pipeline YAML ({@code azure-pipelines-<id>.yml})
 * referencing variable groups ({@code $(VAR)}) only with zero literal secrets.
 */
public final class AzureDevOpsExporter implements CiExporter {

    /** Creates an Azure DevOps pipeline exporter. */
    public AzureDevOpsExporter() {
    }

    @Override
    public String id() {
        return "azure";
    }

    @Override
    public String displayName() {
        return "Azure DevOps Pipelines";
    }

    @Override
    public ExportResult export(ExportRequest request) {
        String cleanId = CiExportSupport.safeId(request.pipelineId());
        String name = CiExportSupport.pipelineName(request.pipeline(), cleanId);
        String cron = CiExportSupport.cronExpression(request.pipeline());
        String buildTool = CiExportSupport.detectBuildTool(request);
        String cmd = CiExportSupport.buildCiCommand(request, buildTool);
        String vmImage = CiExportSupport.runnerVmImage(CiExportSupport.targetPlatform(request.pipeline()));
        List<String> secretVars = CiExportSupport.safeEnvVarKeys(request.secretKeys());

        StringBuilder sb = new StringBuilder();
        sb.append("trigger: none\n");
        sb.append("pr: none\n");
        sb.append("schedules:\n");
        sb.append("  - cron: ").append(CiExportSupport.yamlSingleQuote(cron)).append('\n');
        sb.append("    displayName: ").append(CiExportSupport.yamlSingleQuote("SHAFT Pipeline: " + name)).append('\n');
        sb.append("    branches:\n");
        sb.append("      include:\n");
        sb.append("        - main\n");
        sb.append("    always: true\n");
        sb.append("pool:\n");
        sb.append("  vmImage: ").append(CiExportSupport.yamlSingleQuote(vmImage)).append('\n');
        sb.append("variables:\n");
        sb.append("  - group: shaft-dashboard-secrets\n");
        sb.append("steps:\n");
        sb.append("  - task: JavaToolInstaller@0\n");
        sb.append("    displayName: 'Set up JDK 25'\n");
        sb.append("    inputs:\n");
        sb.append("      versionSpec: '25'\n");
        sb.append("      jdkArchitectureOption: 'x64'\n");
        sb.append("      jdkSourceOption: 'PreInstalled'\n");
        sb.append("  - script: ").append(CiExportSupport.yamlSingleQuote(cmd)).append('\n');
        sb.append("    displayName: 'Run SHAFT tests'\n");
        sb.append("    env:\n");
        if (secretVars.isEmpty()) {
            sb.append("      SHAFT_SECRETS_KEY: $(SHAFT_SECRETS_KEY)\n");
        } else {
            for (String key : secretVars) {
                sb.append("      ").append(key).append(": $(").append(key).append(")\n");
            }
        }
        sb.append("  - task: PublishPipelineArtifact@1\n");
        sb.append("    displayName: 'Publish Allure results'\n");
        sb.append("    condition: succeededOrFailed()\n");
        sb.append("    inputs:\n");
        sb.append("      targetPath: '$(Build.SourcesDirectory)/allure-results'\n");
        sb.append("      artifact: ").append(CiExportSupport.yamlSingleQuote("shaft-allure-" + cleanId)).append('\n');

        String content = sb.toString();
        CiExportSupport.assertValidYaml(content, displayName());
        return new ExportResult(
                id(),
                "azure-pipelines-" + cleanId + ".yml",
                content,
                List.of(
                        "YAML syntax verified with SnakeYAML SafeConstructor",
                        "Secrets bound strictly via Azure DevOps variable group $(VAR) references"),
                Map.of("buildTool", buildTool, "cronExpression", cron, "vmImage", vmImage));
    }
}
