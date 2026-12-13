package com.shaft.mcp;

import com.shaft.capture.guardrail.GithubWorkflowScaffolder;
import org.jspecify.annotations.Nullable;
import org.springframework.ai.tool.annotation.Tool;
import org.springframework.ai.tool.annotation.ToolParam;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.stereotype.Service;

import java.io.IOException;
import java.net.JarURLConnection;
import java.net.URI;
import java.net.URISyntaxException;
import java.net.URL;
import java.net.URLConnection;
import java.nio.charset.StandardCharsets;
import java.nio.file.FileVisitResult;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.SimpleFileVisitor;
import java.nio.file.StandardCopyOption;
import java.nio.file.StandardOpenOption;
import java.nio.file.attribute.BasicFileAttributes;
import java.time.Duration;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.function.Supplier;
import java.util.jar.JarEntry;
import java.util.jar.JarFile;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * MCP project lifecycle tools backed by existing SHAFT generator assets and upgrader scripts.
 */
@Service
public class ShaftProjectService {
    private static final String EXAMPLES_ROOT = "META-INF/shaft-mcp/examples";
    private static final String GIT_HOOKS_DIRECTORY = "tools/git-hooks";
    private static final List<String> SECRET_GUARD_HOOKS = List.of("pre-commit", "pre-push", "secret_guard.py");
    private static final String UPGRADER_RESOURCE = "META-INF/shaft-mcp/upgrade_to_modular_shaft.py";
    private static final String SHAFT_ENGINE_MAVEN_METADATA_URL =
            "https://repo.maven.apache.org/maven2/io/github/shafthq/shaft-engine/maven-metadata.xml";
    private static final int DEFAULT_COMPILE_TIMEOUT_SECONDS = 900;
    private static final List<String> OPTIONAL_MODULES = List.of(
            "shaft-capture",
            "shaft-doctor",
            "shaft-ai",
            "shaft-heal",
            "shaft-browserstack",
            "shaft-video",
            "shaft-visual",
            "shaft-sikulix",
            "shaft-mcp");
    private static final Map<String, Map<String, String>> PROJECTS = projects();

    private final McpWorkspacePolicy workspacePolicy;
    private final McpProcessRunner processRunner;
    private final Path upgraderScript;
    private final List<String> pythonCommand;
    private final Supplier<String> shaftVersionResolver;
    private final McpProjectAgentsHelper agentsHelper;

    /**
     * Creates the default project lifecycle MCP service.
     */
    public ShaftProjectService() {
        this(McpWorkspacePolicy.current(), McpProcessRunner.system(),
                resolveUpgraderScript(), defaultPythonCommand(),
                ShaftProjectService::latestPublishedShaftEngineVersion,
                new McpProjectAgentsHelper());
    }

    @Autowired
    ShaftProjectService(McpProjectAgentsHelper agentsHelper) {
        this(McpWorkspacePolicy.current(), McpProcessRunner.system(),
                resolveUpgraderScript(), defaultPythonCommand(),
                ShaftProjectService::latestPublishedShaftEngineVersion,
                agentsHelper);
    }

    ShaftProjectService(
            McpWorkspacePolicy workspacePolicy,
            McpProcessRunner processRunner,
            Path upgraderScript,
            List<String> pythonCommand) {
        this(workspacePolicy, processRunner, upgraderScript, pythonCommand,
                ShaftProjectService::latestPublishedShaftEngineVersion,
                new McpProjectAgentsHelper());
    }

    ShaftProjectService(
            McpWorkspacePolicy workspacePolicy,
            McpProcessRunner processRunner,
            Path upgraderScript,
            List<String> pythonCommand,
            Supplier<String> shaftVersionResolver) {
        this(workspacePolicy, processRunner, upgraderScript, pythonCommand,
                shaftVersionResolver, new McpProjectAgentsHelper());
    }

    ShaftProjectService(
            McpWorkspacePolicy workspacePolicy,
            McpProcessRunner processRunner,
            Path upgraderScript,
            List<String> pythonCommand,
            Supplier<String> shaftVersionResolver,
            McpProjectAgentsHelper agentsHelper) {
        this.workspacePolicy = Objects.requireNonNull(workspacePolicy, "workspacePolicy");
        this.processRunner = Objects.requireNonNull(processRunner, "processRunner");
        this.upgraderScript = Objects.requireNonNull(upgraderScript, "upgraderScript");
        this.pythonCommand = List.copyOf(Objects.requireNonNull(pythonCommand, "pythonCommand"));
        this.shaftVersionResolver = Objects.requireNonNull(shaftVersionResolver, "shaftVersionResolver");
        this.agentsHelper = Objects.requireNonNull(agentsHelper, "agentsHelper");
    }

    /**
     * Generates a new SHAFT Maven project from the same examples and rules used by the guide generator.
     *
     * @param outputDirectory workspace-relative output directory
     * @param runner TestNG, JUnit, or Cucumber (defaults to TestNG when omitted)
     * @param platform web, mobile, or api where supported by the selected runner (defaults to web when omitted)
     * @param groupId Maven group ID
     * @param artifactId Maven artifact ID; defaults to the guide generator artifact name when blank
     * @param version Maven project version; defaults to 1.0.0 when blank
     * @param shaftVersion optional override for generated project {@code <shaft.version>}
     * @param optionalModules optional SHAFT module artifact IDs
     * @param includeGithubActions whether to include the generated workflow for web/api projects
     * @param includeDependabot whether to include Dependabot configuration
     * @param overwrite whether existing files may be replaced
     * @return generated project details
     */
    @Tool(name = "shaft_project_create", description = "creates a new SHAFT Maven project from the same examples and rules used by the guide generator")
    @SuppressWarnings("PMD.ExcessiveParameterList")
    public McpShaftProjectGenerationResult createProject(
            @ToolParam(required = false, description = "workspace-relative output directory") @Nullable String outputDirectory,
            @ToolParam(required = false, description = "TestNG, JUnit, or Cucumber (default TestNG)") @Nullable String runner,
            @ToolParam(required = false, description = "web, mobile, or api (default web)") @Nullable String platform,
            @ToolParam(required = false, description = "Maven group ID (default io.github.yourUsername)") @Nullable String groupId,
            @ToolParam(required = false, description = "Maven artifact ID") @Nullable String artifactId,
            @ToolParam(required = false, description = "Maven project version (default 1.0.0)") @Nullable String version,
            @ToolParam(required = false, description = "optional override for generated <shaft.version>") @Nullable String shaftVersion,
            @ToolParam(required = false, description = "optional SHAFT module artifact IDs") @Nullable List<String> optionalModules,
            @ToolParam(required = false, description = "include generated GitHub Actions workflow for web/api") @Nullable Boolean includeGithubActions,
            @ToolParam(required = false, description = "include Dependabot configuration") @Nullable Boolean includeDependabot,
            @ToolParam(required = false, description = "replace existing project files") @Nullable Boolean overwrite) {
        return createProject(
                outputDirectory,
                defaultText(runner, "TestNG"),
                defaultText(platform, "web"),
                groupId,
                artifactId,
                version,
                shaftVersion,
                optionalModules == null ? List.of() : optionalModules,
                Boolean.TRUE.equals(includeGithubActions),
                Boolean.TRUE.equals(includeDependabot),
                Boolean.TRUE.equals(overwrite));
    }

    /**
     * Generates a new SHAFT Maven project using primitive boolean options for binary compatibility.
     *
     * @param outputDirectory workspace-relative output directory
     * @param runner TestNG, JUnit, or Cucumber
     * @param platform web, mobile, or api where supported by the selected runner
     * @param groupId Maven group ID
     * @param artifactId Maven artifact ID; defaults to the guide generator artifact name when blank
     * @param version Maven project version; defaults to 1.0.0 when blank
     * @param shaftVersion optional override for generated project {@code <shaft.version>}
     * @param optionalModules optional SHAFT module artifact IDs
     * @param includeGithubActions whether to include the generated workflow for web/api projects
     * @param includeDependabot whether to include Dependabot configuration
     * @param overwrite whether existing files may be replaced
     * @return generated project details
     */
    @SuppressWarnings("PMD.ExcessiveParameterList")
    public McpShaftProjectGenerationResult createProject(
            @Nullable String outputDirectory,
            String runner,
            String platform,
            @Nullable String groupId,
            @Nullable String artifactId,
            @Nullable String version,
            @Nullable String shaftVersion,
            @Nullable List<String> optionalModules,
            boolean includeGithubActions,
            boolean includeDependabot,
            boolean overwrite) {
        String selectedRunner = selectedRunner(runner);
        String selectedPlatform = selectedPlatform(selectedRunner, platform);
        Map<String, String> runnerProjects = PROJECTS.getOrDefault(selectedRunner, Map.of());
        String templateProject = runnerProjects.getOrDefault(selectedPlatform, "");
        String projectArtifactId = text(artifactId).isBlank()
                ? defaultArtifactId(selectedRunner, selectedPlatform)
                : text(artifactId);
        Path output = workspacePolicy.output(text(outputDirectory).isBlank() ? projectArtifactId : outputDirectory,
                "Project output directory");
        if (Files.exists(output) && !overwrite) {
            throw new IllegalArgumentException("Project output directory already exists.");
        }

        List<String> modules = checkedModules(optionalModules, selectedPlatform);
        List<String> warnings = new ArrayList<>();
        try {
            copyResourceDirectory(EXAMPLES_ROOT + "/" + selectedRunner + "/" + templateProject, output, overwrite);
            copySecretGuardHooks(output, overwrite, warnings);
            Path pomPath = output.resolve("pom.xml");
            writeUpdatedProjectPom(pomPath, groupId, projectArtifactId, version, shaftVersion, modules);
            copyOptionalProjectWorkflows(output, selectedPlatform, includeGithubActions, includeDependabot, overwrite);
            return new McpShaftProjectGenerationResult(
                    McpShaftProjectGenerationResult.CURRENT_SCHEMA_VERSION,
                    output,
                    pomPath,
                    selectedRunner,
                    selectedPlatform,
                    templateProject,
                    modules,
                    List.copyOf(warnings));
        } catch (IOException exception) {
            throw new IllegalStateException("SHAFT project could not be generated.", exception);
        }
    }

    /**
     * Creates a SHAFT Maven project and resolves the generated {@code <shaft.version>} from Maven Central.
     *
     * @param outputDirectory workspace-relative output directory
     * @param runner TestNG, JUnit, or Cucumber
     * @param platform web, mobile, or api where supported by the selected runner
     * @param groupId Maven group ID
     * @param artifactId Maven artifact ID
     * @param version Maven project version
     * @param optionalModules optional SHAFT module artifact IDs
     * @param includeGithubActions whether to include a generated GitHub Actions workflow
     * @param includeDependabot whether to include Dependabot configuration
     * @param overwrite whether existing files may be replaced
     * @return generated project details
     */
    @SuppressWarnings("PMD.ExcessiveParameterList")
    public McpShaftProjectGenerationResult createProject(
            String outputDirectory,
            String runner,
            String platform,
            String groupId,
            String artifactId,
            String version,
            List<String> optionalModules,
            boolean includeGithubActions,
            boolean includeDependabot,
            boolean overwrite) {
        return createProject(outputDirectory, runner, platform, groupId, artifactId, version, "",
                optionalModules, includeGithubActions, includeDependabot, overwrite);
    }

    private void writeUpdatedProjectPom(
            Path pomPath,
            @Nullable String groupId,
            String projectArtifactId,
            @Nullable String version,
            @Nullable String shaftVersion,
            List<String> modules) throws IOException {
        String pom = Files.readString(pomPath, StandardCharsets.UTF_8);
        pom = replaceFirst(pom, "<groupId>io\\.github\\.shafthq</groupId>",
                "<groupId>" + escapeXml(defaultText(groupId, "io.github.yourUsername")) + "</groupId>");
        pom = replaceFirst(pom, "<artifactId>.*?</artifactId>",
                "<artifactId>" + escapeXml(projectArtifactId) + "</artifactId>");
        pom = replaceFirst(pom, "<version>1\\.0-SNAPSHOT</version>",
                "<version>" + escapeXml(defaultText(version, "1.0.0")) + "</version>");
        pom = replaceFirst(pom, "<shaft.version>.*?</shaft.version>",
                "<shaft.version>" + escapeXml(resolveShaftVersion(shaftVersion)) + "</shaft.version>");
        Files.writeString(pomPath, addOptionalDependencies(pom, modules), StandardCharsets.UTF_8);
    }

    private static void copyOptionalProjectWorkflows(
            Path output,
            String selectedPlatform,
            boolean includeGithubActions,
            boolean includeDependabot,
            boolean overwrite) throws IOException {
        if (includeGithubActions && !"mobile".equals(selectedPlatform)) {
            copyResourceFile(EXAMPLES_ROOT + "/.github/workflows/" + workflowName(selectedPlatform),
                    output.resolve(".github/workflows/" + workflowName(selectedPlatform)), output, overwrite);
        }
        if (includeDependabot) {
            copyResourceFile(EXAMPLES_ROOT + "/.github/dependabot.yml",
                    output.resolve(".github/dependabot.yml"), output, overwrite);
        }
    }

    /**
     * Runs the existing modular SHAFT project upgrader script against a Java project.
     *
     * @param projectRoot workspace-relative Java/Maven project root (defaults to {@code .} when omitted)
     * @param upgradeType basic, session, or full (defaults to {@code basic} when omitted)
     * @param dryRun whether to preview changes without writing files
     * @param approve explicit approval required when dryRun is false
     * @param shaftVersion optional target SHAFT version
     * @param compileCommand optional compile command string passed to the upgrader
     * @param compileTimeout compile timeout in seconds; defaults to 900 when omitted or non-positive
     * @param skipBaselineCompile whether to pass {@code --skip-baseline-compile}
     * @param allowAiRepair whether to allow the upgrader to use its configured AI repair path
     * @return upgrader process result
     */
    @Tool(name = "shaft_project_upgrade", description = "runs the existing SHAFT modular project upgrader script against the current Java project")
    public McpShaftProjectUpgradeResult upgradeProject(
            @ToolParam(required = false, description = "workspace-relative Java/Maven project root (default .)") @Nullable String projectRoot,
            @ToolParam(required = false, description = "basic, session, or full (default basic)") @Nullable String upgradeType,
            @ToolParam(required = false, description = "preview changes without writing files") @Nullable Boolean dryRun,
            @ToolParam(required = false, description = "explicit approval required when dryRun is false") @Nullable Boolean approve,
            @ToolParam(required = false, description = "optional target SHAFT version") @Nullable String shaftVersion,
            @ToolParam(required = false, description = "optional compile command string passed to the upgrader") @Nullable String compileCommand,
            @ToolParam(required = false, description = "compile timeout in seconds (default 900)") @Nullable Integer compileTimeout,
            @ToolParam(required = false, description = "pass --skip-baseline-compile") @Nullable Boolean skipBaselineCompile,
            @ToolParam(required = false, description = "allow upgrader AI repair path") @Nullable Boolean allowAiRepair) {
        boolean resolvedApprove = Boolean.TRUE.equals(approve);
        boolean resolvedDryRun = dryRun != null ? dryRun : !resolvedApprove;
        int resolvedTimeout = compileTimeout != null ? compileTimeout : 0;
        return upgradeProject(
                defaultText(projectRoot, "."),
                defaultText(upgradeType, "basic"),
                resolvedDryRun,
                resolvedApprove,
                shaftVersion == null ? "" : shaftVersion,
                compileCommand == null ? "" : compileCommand,
                resolvedTimeout,
                Boolean.TRUE.equals(skipBaselineCompile),
                Boolean.TRUE.equals(allowAiRepair));
    }

    /**
     * Runs the existing modular SHAFT project upgrader script using primitive options for binary compatibility.
     *
     * @param projectRoot workspace-relative Java/Maven project root
     * @param upgradeType basic, session, or full
     * @param dryRun whether to preview changes without writing files
     * @param approve explicit approval required when dryRun is false
     * @param shaftVersion optional target SHAFT version
     * @param compileCommand optional compile command string passed to the upgrader
     * @param compileTimeout compile timeout in seconds; defaults to 900 when non-positive
     * @param skipBaselineCompile whether to pass --skip-baseline-compile
     * @param allowAiRepair whether to allow the upgrader to use its configured AI repair path
     * @return upgrader process result
     */
    public McpShaftProjectUpgradeResult upgradeProject(
            String projectRoot,
            String upgradeType,
            boolean dryRun,
            boolean approve,
            @Nullable String shaftVersion,
            @Nullable String compileCommand,
            int compileTimeout,
            boolean skipBaselineCompile,
            boolean allowAiRepair) {
        if (!dryRun && !approve) {
            throw new IllegalArgumentException("Project upgrade mutation requires approve=true.");
        }
        Path root = workspacePolicy.existing(projectRoot, "Project root");
        int timeoutSeconds = compileTimeout > 0 ? compileTimeout : DEFAULT_COMPILE_TIMEOUT_SECONDS;
        Path report = root.resolve("target/shaft-upgrader/upgrade-report.json").normalize();
        List<String> command = buildUpgraderCommand(
                root, report, validUpgradeType(upgradeType), timeoutSeconds,
                dryRun, shaftVersion, compileCommand, skipBaselineCompile, allowAiRepair);

        McpProcessRunner.ProcessResult result = processRunner.run(
                command,
                root,
                Map.of(),
                Duration.ofSeconds(timeoutSeconds + 60L));
        return new McpShaftProjectUpgradeResult(
                McpShaftProjectUpgradeResult.CURRENT_SCHEMA_VERSION,
                root,
                report,
                dryRun,
                result.exitCode(),
                result.stdout(),
                result.stderr(),
                result.timedOut(),
                command);
    }

    private List<String> buildUpgraderCommand(
            Path root,
            Path report,
            String upgradeType,
            int timeoutSeconds,
            boolean dryRun,
            @Nullable String shaftVersion,
            @Nullable String compileCommand,
            boolean skipBaselineCompile,
            boolean allowAiRepair) {
        List<String> command = new ArrayList<>(pythonCommand);
        command.add(upgraderScript.toString());
        command.add("--project");
        command.add(root.toString());
        command.add("--upgrade-type");
        command.add(upgradeType);
        command.add("--compile-timeout");
        command.add(Integer.toString(timeoutSeconds));
        if (dryRun) {
            command.add("--dry-run");
        } else {
            command.add("--yes");
            command.add("--report");
            command.add(report.toString());
        }
        if (!text(shaftVersion).isBlank()) {
            command.add("--shaft-version");
            command.add(text(shaftVersion));
        }
        if (!text(compileCommand).isBlank()) {
            command.add("--compile-command");
            command.add(text(compileCommand));
        }
        if (skipBaselineCompile) {
            command.add("--skip-baseline-compile");
        }
        if (!allowAiRepair) {
            command.add("--no-ai");
        }
        return command;
    }

    /**
     * Installs the self-contained {@code shaft-developer} skill, L0/L1/L2 digests, and host instruction files.
     *
     * <p>When the canonical {@code .agents/skills/shaft-developer/} tree is installed (including {@code loop="all"}),
     * Claude, Grok, and OpenCode receive concise {@code <=10}-line redirect {@code SKILL.md} pointers instead of
     * duplicating the full skill bundle. Single-host {@code claude}, {@code grok}, or {@code opencode} installs receive
     * a complete working skill bundle in their own skill root.
     *
     * @param loop {@code all}, or one {@code initAgentsSupported} host from {@code scripts/mcp/agent_hosts.json}
     * @param targetDirectory workspace-relative existing test repo directory
     * @param overwrite whether existing SHAFT-owned skill files may be replaced
     * @return generated agent-scaffolding details
     */
    @Tool(name = "shaft_project_init_agents", description = "installs the shaft-developer skill and host instructions for one or all coding-agent loops; overwrite=true replaces only SHAFT-owned files")
    public McpShaftProjectInitAgentsResult initAgents(
            @ToolParam(required = false, description = "all, or one supported host id (default all)") @Nullable String loop,
            @ToolParam(required = false, description = "workspace-relative target directory (default .)") @Nullable String targetDirectory,
            @ToolParam(required = false, description = "replace existing SHAFT-owned skill files") @Nullable Boolean overwrite) {
        return initAgents(defaultText(loop, "all"), defaultText(targetDirectory, "."), Boolean.TRUE.equals(overwrite));
    }

    /**
     * Installs the self-contained {@code shaft-developer} skill and host instructions using primitive overwrite.
     *
     * @param loop {@code all}, or one {@code initAgentsSupported} host from {@code scripts/mcp/agent_hosts.json}
     * @param targetDirectory workspace-relative existing test repo directory
     * @param overwrite whether existing SHAFT-owned skill files may be replaced
     * @return generated agent-scaffolding details
     */
    public McpShaftProjectInitAgentsResult initAgents(String loop, @Nullable String targetDirectory, boolean overwrite) {
        return agentsHelper.initAgents(workspacePolicy, loop, targetDirectory, overwrite);
    }

    private static Map<String, Map<String, String>> projects() {
        Map<String, Map<String, String>> projects = new LinkedHashMap<>();
        projects.put("TestNG", Map.of("web", "shaft-testng-web", "mobile", "shaft-testng-mobile",
                "api", "shaft-testng-api"));
        projects.put("JUnit", Map.of("web", "shaft-junit-web", "mobile", "shaft-junit-mobile",
                "api", "shaft-junit-api"));
        projects.put("Cucumber", Map.of("web", "shaft-cucumber-web"));
        return projects;
    }

    private static String selectedRunner(String value) {
        String normalized = text(value);
        return PROJECTS.keySet().stream()
                .filter(runner -> runner.equalsIgnoreCase(normalized))
                .findFirst()
                .orElseThrow(() -> new IllegalArgumentException("Unsupported SHAFT project runner: " + value));
    }

    private static String selectedPlatform(String runner, String value) {
        String normalized = text(value).toLowerCase(Locale.ROOT);
        Map<String, String> runnerProjects = PROJECTS.get(runner);
        if (runnerProjects == null || !runnerProjects.containsKey(normalized)) {
            throw new IllegalArgumentException("Unsupported SHAFT project platform for " + runner + ": " + value);
        }
        return normalized;
    }

    private static List<String> checkedModules(@Nullable List<String> modules, String platform) {
        Set<String> checked = new LinkedHashSet<>();
        if (modules != null) {
            for (String module : modules) {
                String normalized = text(module);
                if (!normalized.isBlank() && OPTIONAL_MODULES.contains(normalized)) {
                    checked.add(normalized);
                }
            }
        }
        if ("web".equals(platform)) {
            checked.add("shaft-visual");
        }
        return List.copyOf(checked);
    }

    private static String addOptionalDependencies(String pom, List<String> modules) {
        List<String> missing = modules.stream()
                .filter(module -> !pom.contains("<artifactId>" + module + "</artifactId>"))
                .toList();
        if (missing.isEmpty()) {
            return pom;
        }
        StringBuilder block = new StringBuilder();
        for (String module : missing) {
            block.append("        <dependency>\n")
                    .append("            <groupId>io.github.shafthq</groupId>\n")
                    .append("            <artifactId>").append(module).append("</artifactId>\n")
                    .append("        </dependency>\n");
        }
        String marker = "\\R    </dependencies>\\R    <build>";
        if (!Pattern.compile(marker).matcher(pom).find()) {
            throw new IllegalArgumentException("Could not locate project dependency section in pom.xml");
        }
        return pom.replaceFirst(marker, Matcher.quoteReplacement("\n" + block + "    </dependencies>\n    <build>"));
    }

    /**
     * Ships the secret-guard git hooks (#7177): enable them with {@code git config core.hooksPath tools/git-hooks}.
     */
    private static void copySecretGuardHooks(Path output, boolean overwrite, List<String> warnings) throws IOException {
        for (String hook : SECRET_GUARD_HOOKS) {
            Path destination = output.resolve(GIT_HOOKS_DIRECTORY + "/" + hook);
            copyResourceFile(EXAMPLES_ROOT + "/" + GIT_HOOKS_DIRECTORY + "/" + hook, destination, output, overwrite);
            if (!destination.toFile().setExecutable(true, false)) {
                warnings.add("Could not mark " + GIT_HOOKS_DIRECTORY + "/" + hook + " executable; run chmod +x on it.");
            }
        }
    }

    private static void copyResourceDirectory(String resourceRoot, Path target, boolean overwrite) throws IOException {
        URL url = resource(resourceRoot);
        try {
            if ("file".equalsIgnoreCase(url.getProtocol())) {
                Path source = Path.of(url.toURI());
                Files.walkFileTree(source, new SimpleFileVisitor<>() {
                    @Override
                    public FileVisitResult visitFile(Path file, BasicFileAttributes attrs) throws IOException {
                        copyFile(file, target.resolve(source.relativize(file).toString()), target, overwrite);
                        return FileVisitResult.CONTINUE;
                    }
                });
                return;
            }
            if ("jar".equalsIgnoreCase(url.getProtocol())) {
                JarURLConnection connection = (JarURLConnection) url.openConnection();
                String prefix = connection.getEntryName() + "/";
                try (JarFile jar = connection.getJarFile()) {
                    extractArchiveEntries(jar, prefix, target, overwrite);
                }
                return;
            }
            throw new IOException("Unsupported project generator resource protocol: " + url.getProtocol());
        } catch (IOException exception) {
            throw exception;
        } catch (Exception exception) {
            throw new IOException("Project generator resources could not be read.", exception);
        }
    }

    static void extractArchiveEntries(JarFile archive, String prefix, Path extractionRoot, boolean overwrite)
            throws IOException {
        for (JarEntry entry : archive.stream()
                .filter(candidate -> candidate.getName().startsWith(prefix)).toList()) {
            String relativePath = entry.getName().substring(prefix.length());
            if (relativePath.isEmpty()) {
                continue;
            }
            Path destination = safeArchiveDestination(extractionRoot, relativePath);
            if (entry.isDirectory()) {
                Files.createDirectories(destination);
                continue;
            }
            try (var input = archive.getInputStream(entry)) {
                copyFile(input.readAllBytes(), destination, extractionRoot, overwrite);
            }
        }
    }

    static Path safeArchiveDestination(Path extractionRoot, String archiveEntryName) {
        if (archiveEntryName == null || archiveEntryName.isBlank()) {
            throw new IllegalArgumentException("Archive entry name must not be blank.");
        }
        Path root = extractionRoot.toAbsolutePath().normalize();
        Path entryPath = Path.of(archiveEntryName.replace('\\', '/')).normalize();
        if (entryPath.isAbsolute()) {
            throw new IllegalArgumentException("Archive entry escaped the extraction directory.");
        }
        Path destination = root.resolve(entryPath).normalize();
        if (!destination.startsWith(root)) {
            throw new IllegalArgumentException("Archive entry escaped the extraction directory.");
        }
        return safeDestination(destination, root);
    }

    private static void copyResourceFile(String resourceName, Path destination, Path targetRoot, boolean overwrite)
            throws IOException {
        try (var input = resource(resourceName).openStream()) {
            copyFile(input.readAllBytes(), destination, targetRoot, overwrite);
        }
    }

    private static void copyFile(Path source, Path destination, Path targetRoot, boolean overwrite) throws IOException {
        Path normalized = safeDestination(destination, targetRoot);
        Files.createDirectories(normalized.getParent());
        if (overwrite) {
            Files.copy(source, normalized, StandardCopyOption.REPLACE_EXISTING);
        } else {
            Files.copy(source, normalized);
        }
    }

    private static void copyFile(byte[] content, Path destination, Path targetRoot, boolean overwrite)
            throws IOException {
        Path normalized = safeDestination(destination, targetRoot);
        Files.createDirectories(normalized.getParent());
        if (overwrite) {
            Files.write(normalized, content);
        } else {
            Files.write(normalized, content, StandardOpenOption.CREATE_NEW);
        }
    }

    static Path safeDestination(Path destination, @Nullable Path targetRoot) {
        Path normalized = destination.toAbsolutePath().normalize();
        if (targetRoot == null) {
            return normalized;
        }
        Path root = targetRoot.toAbsolutePath().normalize();
        if (!normalized.startsWith(root)) {
            throw new IllegalArgumentException("Generated project file escaped the output directory.");
        }
        refuseLinkedWrite(normalized, root);
        try {
            Path existingRoot = root;
            while (existingRoot != null && !Files.exists(existingRoot)) {
                existingRoot = existingRoot.getParent();
            }
            if (existingRoot == null) {
                throw new IllegalArgumentException("Generated project file could not be safely resolved.");
            }
            Path realRoot = existingRoot.toRealPath();
            Path existing = normalized;
            while (existing != null && !Files.exists(existing)) {
                existing = existing.getParent();
            }
            if (existing == null || !existing.toRealPath().startsWith(realRoot)) {
                throw new IllegalArgumentException("Generated project file escaped the output directory.");
            }
        } catch (IOException exception) {
            throw new IllegalArgumentException("Generated project file could not be safely resolved.", exception);
        }
        return normalized;
    }

    private static void refuseLinkedWrite(Path destination, Path root) {
        if (McpProjectAgentsHelper.containsLinkOrJunction(destination, root)) {
            throw new IllegalArgumentException("Refusing to write through a symlink or junction: " + destination);
        }
    }

    static URL resource(String resourceName) throws IOException {
        URL url = ShaftProjectService.class.getClassLoader().getResource(resourceName);
        if (url == null) {
            throw new IOException("Missing SHAFT project generator resource: " + resourceName);
        }
        return url;
    }

    private static Path resolveUpgraderScript() {
        Path sourceTreeScript = McpRuntimePaths.currentRoot()
                .resolve("shaft-upgrader")
                .resolve("upgrade_to_modular_shaft.py");
        if (Files.isRegularFile(sourceTreeScript)) {
            return sourceTreeScript;
        }
        Path cached = McpRuntimePaths.applicationDataRoot()
                .resolve("tools")
                .resolve("upgrade_to_modular_shaft.py");
        try {
            URL resource = resource(UPGRADER_RESOURCE);
            Files.createDirectories(cached.getParent());
            try (var input = resource.openStream()) {
                Files.write(cached, input.readAllBytes());
            }
            return cached;
        } catch (IOException exception) {
            throw new IllegalStateException("SHAFT upgrader script could not be resolved.", exception);
        }
    }

    private static List<String> defaultPythonCommand() {
        String os = System.getProperty("os.name", "").toLowerCase(Locale.ROOT);
        return os.contains("win") ? List.of("py", "-3") : List.of("python3");
    }

    private static String validUpgradeType(String value) {
        String normalized = text(value).toLowerCase(Locale.ROOT);
        if (Set.of("basic", "session", "full").contains(normalized)) {
            return normalized;
        }
        throw new IllegalArgumentException("Unsupported SHAFT project upgrade type: " + value);
    }

    private static String workflowName(String platform) {
        return "web".equals(platform) ? "web.yml" : "api.yml";
    }

    private String resolveShaftVersion(@Nullable String requestedVersion) {
        String requested = text(requestedVersion);
        if (!requested.isBlank()) {
            return requested;
        }
        String resolved = text(shaftVersionResolver.get());
        if (resolved.isBlank()) {
            throw new IllegalStateException("Latest SHAFT Engine version could not be resolved.");
        }
        return resolved;
    }

    private static String latestPublishedShaftEngineVersion() {
        try {
            String metadata = readTextFromUrl(SHAFT_ENGINE_MAVEN_METADATA_URL);
            String release = firstXmlMatch(metadata, "<release>([^<]+)</release>");
            if (isStableVersion(release)) {
                return release;
            }
            String latest = firstXmlMatch(metadata, "<latest>([^<]+)</latest>");
            if (isStableVersion(latest)) {
                return latest;
            }
            return latestStableVersionFromVersions(metadata);
        } catch (IOException | URISyntaxException exception) {
            throw new IllegalStateException(
                    "Could not resolve latest SHAFT Engine version from Maven Central.",
                    exception);
        }
    }

    private static String firstXmlMatch(String metadata, String expression) {
        Matcher matcher = Pattern.compile(expression).matcher(metadata);
        return matcher.find() ? text(matcher.group(1)) : "";
    }

    private static String latestStableVersionFromVersions(String metadata) {
        Matcher matcher = Pattern.compile("<version>([^<]+)</version>").matcher(metadata);
        String selected = "";
        while (matcher.find()) {
            String candidate = text(matcher.group(1));
            if (!isStableVersion(candidate) || candidate.isBlank()) {
                continue;
            }
            if (compareVersions(candidate, selected) > 0) {
                selected = candidate;
            }
        }
        if (selected.isBlank()) {
            throw new IllegalStateException("Could not resolve a stable SHAFT Engine version.");
        }
        return selected;
    }

    private static boolean isStableVersion(String version) {
        String normalized = text(version).toLowerCase(Locale.ROOT);
        return !normalized.isBlank()
                && !normalized.contains("snapshot")
                && !normalized.contains("alpha")
                && !normalized.contains("beta")
                && !normalized.contains("rc")
                && !normalized.contains("milestone")
                && !normalized.contains("preview")
                && !normalized.contains("ea");
    }

    private static int compareVersions(String left, String right) {
        String[] leftParts = text(left).split("\\.", -1);
        String[] rightParts = text(right).split("\\.", -1);
        int maxLength = Math.max(leftParts.length, rightParts.length);
        for (int index = 0; index < maxLength; index++) {
            long leftValue = index < leftParts.length ? numericPart(leftParts[index]) : 0L;
            long rightValue = index < rightParts.length ? numericPart(rightParts[index]) : 0L;
            if (leftValue != rightValue) {
                return Long.compare(leftValue, rightValue);
            }
        }
        return Integer.compare(leftParts.length, rightParts.length);
    }

    private static long numericPart(String part) {
        String digits = text(part).replaceAll("[^0-9]", "");
        if (digits.isBlank()) {
            return 0L;
        }
        return Long.parseLong(digits);
    }

    private static String readTextFromUrl(String target) throws IOException, URISyntaxException {
        URL url = new URI(target).toURL();
        URLConnection connection = url.openConnection();
        connection.setConnectTimeout(5000);
        connection.setReadTimeout(5000);
        try (var input = connection.getInputStream()) {
            return new String(input.readAllBytes(), StandardCharsets.UTF_8);
        }
    }

    private static String defaultArtifactId(String runner, String platform) {
        return "shaft-" + platform.toLowerCase(Locale.ROOT) + "-" + runner.toLowerCase(Locale.ROOT);
    }

    private static String escapeXml(String value) {
        return value.replace("&", "&amp;")
                .replace("<", "&lt;")
                .replace(">", "&gt;")
                .replace("\"", "&quot;")
                .replace("'", "&apos;");
    }

    private static String replaceFirst(String text, String regex, String replacement) {
        return text.replaceFirst(regex, Matcher.quoteReplacement(replacement));
    }

    private static String defaultText(@Nullable String value, String defaultValue) {
        String text = text(value);
        return text.isBlank() ? defaultValue : text;
    }

    /**
     * Generates a standalone GitHub Actions test workflow for an existing Maven or Gradle SHAFT repo (#8339).
     *
     * @param projectDir workspace-relative project directory
     * @param browsers list of browser matrix targets
     * @param javaVersion Java version (default 25)
     * @param buildTool {@code auto|maven|gradle}
     * @param os GitHub Actions runner OS (default {@code ubuntu-latest})
     * @param overwrite whether to overwrite an existing workflow
     * @return outcome metadata map
     */
    @Tool(name = "shaft_project_init_ci", description = "generates .github/workflows/shaft-tests.yml for an existing Maven or Gradle SHAFT repository with headless browser matrix and Allure upload")
    public Map<String, Object> initCi(
            @ToolParam(required = false, description = "workspace-relative project directory") @Nullable String projectDir,
            @ToolParam(required = false, description = "list of browser matrix targets e.g. [chrome, firefox]") @Nullable List<String> browsers,
            @ToolParam(required = false, description = "Java version (default 25)") @Nullable String javaVersion,
            @ToolParam(required = false, description = "auto|maven|gradle (default auto)") @Nullable String buildTool,
            @ToolParam(required = false, description = "GitHub Actions runner OS (default ubuntu-latest)") @Nullable String os,
            @ToolParam(required = false, description = "overwrite existing workflow if present") @Nullable Boolean overwrite) {
        Path root = (projectDir == null || projectDir.isBlank())
                ? workspacePolicy.root()
                : workspacePolicy.existing(projectDir, "Project CI root");
        return GithubWorkflowScaffolder.initCi(
                root,
                browsers == null ? List.of() : browsers,
                javaVersion == null ? "" : javaVersion,
                buildTool == null ? "auto" : buildTool,
                os == null ? "" : os,
                Boolean.TRUE.equals(overwrite));
    }

    static String text(@Nullable String value) {
        return value == null ? "" : value.trim();
    }
}
