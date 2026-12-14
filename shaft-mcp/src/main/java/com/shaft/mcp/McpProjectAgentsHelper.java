package com.shaft.mcp;

import org.jspecify.annotations.Nullable;
import org.springframework.stereotype.Component;

import java.io.IOException;
import java.net.JarURLConnection;
import java.net.URL;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.LinkOption;
import java.nio.file.Path;
import java.nio.file.attribute.BasicFileAttributes;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.jar.JarEntry;
import java.util.jar.JarFile;
import java.util.stream.Collectors;

/**
 * Spring-injected helper executing coding-agent skill-pack and host-adapter scaffolding
 * delegated from {@link ShaftProjectService#initAgents}.
 */
@Component
class McpProjectAgentsHelper {
    private static final String SHAFT_SKILLS_ROOT = "META-INF/shaft-mcp/shaft-skills";
    private static final String ROUTER_SKILL_NAME = "shaft-developer";
    private static final String ROUTER_SKILL_REL = "shaft-developer/SKILL.md";
    private static final String CANONICAL_ROUTER_PATH = ".agents/skills/shaft-developer/SKILL.md";
    private static final String GROK_ROUTER_PATH = ".grok/skills/shaft-developer/SKILL.md";
    private static final String OPENCODE_ROUTER_PATH = ".opencode/skills/shaft-developer/SKILL.md";
    private static final String SKILL_PACK_MANIFEST = ".shaft-mcp-managed-files";
    private static final String SKILL_PACK_MANIFEST_HEADER = "# SHAFT MCP managed skill files";
    private static final String SHARED_AGENTS_HOST = "agents";
    private static final String GEMINI_AGENTS_IMPORT = "@AGENTS.md";
    private static final List<String> ALL_AGENT_HOSTS = List.of(
            "codex", "claude", "copilot", "grok", "antigravity", "vscode", "opencode",
            "gemini", "cursor", "windsurf", "cline", "roo", "junie", "kiro");
    private static final Set<String> CANONICAL_SKILL_HOSTS = Set.of(
            "codex", "copilot", "antigravity", "vscode", "gemini", "cursor",
            "windsurf", "cline", "roo", "junie", "kiro");
    private static final List<String> AGENTS_MD_HOSTS = List.of(
            "codex", "grok", "antigravity", "opencode", "cursor");
    private static final Map<String, String> STANDALONE_RULE_ADAPTERS = standaloneRuleAdapters();
    private static final Map<String, String> SIBLING_SKILL_ROOTS = siblingSkillRoots();
    private static final List<String> LEGACY_SKILL_CLEANUP_ROOTS = List.of(
            ".agents/skills", ".claude/skills", ".grok/skills", ".opencode/skills",
            ".github/skills", ".github/instructions");
    private static final Set<String> CONSUMER_EXCLUDED_NAMES = Set.of(
            "INVENTORY.md", "QUALITY.md", "quality-review.json", "evaluation-prompts.md", "README.md");
    private static final List<String> RETIRED_SHAFT_SKILL_DIRECTORIES = List.of(
            "act-as-shaft-dev",
            "analyzing-shaft-failures",
            "choosing-shaft-locators",
            "planning-shaft-tests",
            "recording-shaft-tests-with-mcp",
            "shaft-accessibility-testing",
            "shaft-android-apk-select",
            "shaft-api-testing",
            "shaft-assertions",
            "shaft-automated-test-authoring",
            "shaft-browserstack-native",
            "shaft-change-verification",
            "shaft-cli",
            "shaft-database-testing",
            "shaft-defect-reporting",
            "shaft-docs-hygiene",
            "shaft-execution-reporting",
            "shaft-failure-analysis",
            "shaft-flaky-test-analysis",
            "shaft-fluent-api",
            "shaft-guide-search",
            "shaft-ios-ipa-acceptance",
            "shaft-locator-design",
            "shaft-mcp",
            "shaft-mobile-actions",
            "shaft-mobile-env",
            "shaft-mobile-retest-hygiene",
            "shaft-nonfunctional-test-design",
            "shaft-page-objects",
            "shaft-recording-codegen",
            "shaft-requirements-analysis",
            "shaft-stakeholder-reporting",
            "shaft-test-case-design",
            "shaft-test-completion",
            "shaft-test-data-design",
            "shaft-test-environment",
            "shaft-test-execution",
            "shaft-test-monitoring",
            "shaft-test-planning",
            "shaft-test-recording",
            "shaft-web-actions",
            "verifying-and-applying-shaft-changes",
            "writing-shaft-tests");

    private record ManagedSpan(int start, int end) {
    }

    McpShaftProjectInitAgentsResult initAgents(
            McpWorkspacePolicy workspacePolicy,
            String loop,
            @Nullable String targetDirectory,
            boolean overwrite) {
        String selectedLoop = selectedAgentLoop(loop);
        String effectiveTarget = (targetDirectory == null || targetDirectory.isBlank()) ? "." : targetDirectory;
        Path target = workspacePolicy.output(
                effectiveTarget,
                "Agent scaffolding target directory");
        List<Path> generatedFiles = new ArrayList<>();
        List<String> warnings = new ArrayList<>();
        try {
            Files.createDirectories(target);
            Set<String> hosts = agentHosts(target, selectedLoop);
            Map<String, String> skills = bundledSkillFiles();
            cleanupOwnedRetiredSkills(target);
            installSkillTrees(target, hosts, skills, overwrite, generatedFiles, warnings);
            installHostAdapters(target, hosts, generatedFiles, warnings);
            return new McpShaftProjectInitAgentsResult(
                    McpShaftProjectInitAgentsResult.CURRENT_SCHEMA_VERSION,
                    target,
                    selectedLoop,
                    generatedFiles,
                    warnings);
        } catch (IOException exception) {
            throw new IllegalStateException("SHAFT agent scaffolding could not be generated.", exception);
        }
    }

    private static Map<String, String> standaloneRuleAdapters() {
        Map<String, String> adapters = new LinkedHashMap<>();
        adapters.put("windsurf", ".windsurf/rules/shaft.md");
        adapters.put("cline", ".clinerules/shaft.md");
        adapters.put("roo", ".roo/rules/shaft.md");
        adapters.put("junie", ".junie/guidelines.md");
        adapters.put("kiro", ".kiro/steering/shaft.md");
        return Map.copyOf(adapters);
    }

    private static Map<String, String> siblingSkillRoots() {
        Map<String, String> roots = new LinkedHashMap<>();
        roots.put("claude", ".claude/skills");
        roots.put("grok", ".grok/skills");
        roots.put("opencode", ".opencode/skills");
        return Map.copyOf(roots);
    }

    private static Map<String, String> redirectSkillFiles() {
        String redirect = "---\n"
                + "name: shaft-developer\n"
                + "description: Canonical SHAFT Engine test-automation router and skill entrypoint.\n"
                + "---\n\n"
                + "# SHAFT Developer\n\n"
                + "Read and follow the canonical skill bundle at "
                + "[`.agents/skills/shaft-developer/SKILL.md`](../../../.agents/skills/shaft-developer/SKILL.md) "
                + "and load routed references from `.agents/skills/shaft-developer/references/`.\n";
        return Map.of(ROUTER_SKILL_REL, redirect);
    }

    private static String selectedAgentLoop(String value) {
        String normalized = ShaftProjectService.text(value).toLowerCase(Locale.ROOT);
        if ("all".equals(normalized) || ALL_AGENT_HOSTS.contains(normalized)) {
            return normalized;
        }
        throw new IllegalArgumentException("Unsupported SHAFT agent loop: " + value);
    }

    private static Set<String> agentHosts(Path target, String selectedLoop) throws IOException {
        Set<String> hosts = new LinkedHashSet<>();
        if ("all".equals(selectedLoop)) {
            hosts.addAll(ALL_AGENT_HOSTS);
        } else {
            hosts.add(selectedLoop);
        }
        Path agentsFile = target.resolve("AGENTS.md");
        recognizeManagedHosts(agentsFile, hosts, AGENTS_MD_HOSTS);
        recognizeSharedAgentsBlock(agentsFile, hosts);
        recognizeManagedHost(target.resolve("CLAUDE.md"), hosts, "claude");
        recognizeManagedHost(target.resolve(".claude/CLAUDE.md"), hosts, "claude");
        recognizeManagedHost(target.resolve(".github/copilot-instructions.md"), hosts, "vscode");
        recognizeGeminiAdapter(target, agentsFile, hosts);
        for (Map.Entry<String, String> adapter : STANDALONE_RULE_ADAPTERS.entrySet()) {
            recognizeManagedHost(target.resolve(adapter.getValue()), hosts, adapter.getKey());
        }
        return hosts;
    }

    private static void recognizeGeminiAdapter(Path target, Path agentsFile, Set<String> hosts) throws IOException {
        Path geminiFile = target.resolve("GEMINI.md");
        if (!Files.isRegularFile(geminiFile) || !containsManagedBlock(agentsFile, SHARED_AGENTS_HOST)) {
            return;
        }
        if (Files.readString(geminiFile, StandardCharsets.UTF_8).contains(GEMINI_AGENTS_IMPORT)) {
            hosts.add("gemini");
        }
    }

    private static void recognizeManagedHosts(Path file, Set<String> hosts, List<String> candidates) throws IOException {
        if (!Files.isRegularFile(file)) {
            return;
        }
        String content = Files.readString(file, StandardCharsets.UTF_8);
        for (String host : candidates) {
            if (content.contains(managedBlockStart(host))) {
                hosts.add(host);
            }
        }
    }

    private static void recognizeSharedAgentsBlock(Path file, Set<String> hosts) throws IOException {
        if (!containsManagedBlock(file, SHARED_AGENTS_HOST)) {
            return;
        }
        String content = Files.readString(file, StandardCharsets.UTF_8);
        if (content.contains(CANONICAL_ROUTER_PATH)) {
            hosts.add("codex");
            return;
        }
        if (content.contains(GROK_ROUTER_PATH)) {
            hosts.add("grok");
            return;
        }
        if (content.contains(OPENCODE_ROUTER_PATH)) {
            hosts.add("opencode");
        }
    }

    private static void recognizeManagedHost(Path file, Set<String> hosts, String host) throws IOException {
        if (containsManagedBlock(file, host)) {
            hosts.add(host);
        }
    }

    private static boolean containsManagedBlock(Path file, String host) throws IOException {
        return Files.isRegularFile(file)
                && Files.readString(file, StandardCharsets.UTF_8).contains(managedBlockStart(host));
    }

    private static void installSkillTrees(
            Path target,
            Set<String> hosts,
            Map<String, String> skillFiles,
            boolean overwrite,
            List<Path> generatedFiles,
            List<String> warnings) throws IOException {
        boolean hasCanonical = hosts.stream().anyMatch(CANONICAL_SKILL_HOSTS::contains);
        if (hasCanonical) {
            installSkills(target.resolve(".agents/skills"), target, skillFiles, overwrite, generatedFiles, warnings);
        }
        Map<String, String> siblingPayload = hasCanonical ? redirectSkillFiles() : skillFiles;
        for (Map.Entry<String, String> sibling : SIBLING_SKILL_ROOTS.entrySet()) {
            if (!hosts.contains(sibling.getKey())) {
                continue;
            }
            Path skillRoot = target.resolve(sibling.getValue());
            if (hasCanonical && overwrite) {
                prunePreviouslyManagedSiblingDuplicates(skillRoot, target, siblingPayload.keySet(), warnings);
            }
            installSkills(skillRoot, target, siblingPayload, overwrite, generatedFiles, warnings);
        }
    }

    private static void prunePreviouslyManagedSiblingDuplicates(
            Path skillRoot,
            Path targetRoot,
            Set<String> retainedRelatives,
            List<String> warnings) throws IOException {
        if (containsLinkOrJunction(skillRoot, targetRoot) || !Files.isDirectory(skillRoot)) {
            return;
        }
        Set<String> previouslyManaged = managedSkillFiles(skillRoot, targetRoot, warnings);
        if (previouslyManaged.isEmpty()) {
            return;
        }
        for (String relativePath : previouslyManaged) {
            if (retainedRelatives.contains(relativePath)) {
                continue;
            }
            Path stale = ShaftProjectService.safeArchiveDestination(skillRoot, relativePath);
            if (!isLinkOrJunction(stale)) {
                Files.deleteIfExists(stale);
                pruneEmptyParents(stale.getParent(), skillRoot);
            }
        }
        Set<String> remaining = new LinkedHashSet<>(previouslyManaged);
        remaining.retainAll(retainedRelatives);
        writeSkillPackManifest(skillRoot, targetRoot, remaining, new ArrayList<>(), warnings);
    }

    private static void pruneEmptyParents(@Nullable Path directory, Path stopExclusive) throws IOException {
        Path current = directory;
        Path boundary = stopExclusive.toAbsolutePath().normalize();
        while (current != null && !current.toAbsolutePath().normalize().equals(boundary)) {
            if (!Files.isDirectory(current, LinkOption.NOFOLLOW_LINKS)) {
                break;
            }
            try (var stream = Files.newDirectoryStream(current)) {
                if (stream.iterator().hasNext()) {
                    break;
                }
            }
            Files.deleteIfExists(current);
            current = current.getParent();
        }
    }

    private static void installSkills(
            Path skillRoot,
            Path target,
            Map<String, String> skillFiles,
            boolean overwrite,
            List<Path> generatedFiles,
            List<String> warnings) throws IOException {
        Set<String> managedFiles = managedSkillFiles(skillRoot, target, warnings);
        for (Map.Entry<String, String> skillFile : skillFiles.entrySet()) {
            String relativePath = skillFile.getKey();
            Path planned = skillRoot.resolve(relativePath);
            if (containsLinkOrJunction(planned, target)) {
                warnings.add("Refusing to write through a symlink or junction: " + planned);
                continue;
            }
            Path destination = ShaftProjectService.safeArchiveDestination(skillRoot, relativePath);
            if (writeGeneratedFile(destination, target, skillFile.getValue(), relativePath,
                    managedFiles, overwrite, generatedFiles, warnings)) {
                managedFiles.add(relativePath);
            }
        }
        writeSkillPackManifest(skillRoot, target, managedFiles, generatedFiles, warnings);
    }

    private static void installHostAdapters(
            Path target,
            Set<String> hosts,
            List<Path> generatedFiles,
            List<String> warnings) throws IOException {
        if (hosts.stream().anyMatch(AGENTS_MD_HOSTS::contains)
                || hosts.contains("copilot")
                || hosts.contains("gemini")) {
            writeSharedAgentsBlock(target.resolve("AGENTS.md"), target, agentsRouterPath(hosts),
                    generatedFiles, warnings);
        }
        if (hosts.contains("gemini")) {
            writeGeminiAdapter(target.resolve("GEMINI.md"), target, generatedFiles);
        }
        if (hosts.contains("claude")) {
            writeClaudeAdapters(target, generatedFiles, warnings);
        }
        if (hosts.contains("vscode") || hosts.contains("copilot")) {
            writeManagedBlock(target.resolve(".github/copilot-instructions.md"), target, "vscode",
                    CANONICAL_ROUTER_PATH, generatedFiles, warnings);
        }
        for (Map.Entry<String, String> adapter : STANDALONE_RULE_ADAPTERS.entrySet()) {
            if (hosts.contains(adapter.getKey())) {
                writeManagedBlock(target.resolve(adapter.getValue()), target, adapter.getKey(),
                        CANONICAL_ROUTER_PATH, generatedFiles, warnings);
            }
        }
    }

    private static void writeClaudeAdapters(
            Path target,
            List<Path> generatedFiles,
            List<String> warnings) throws IOException {
        Path rootAdapter = target.resolve("CLAUDE.md");
        Path nestedAdapter = target.resolve(".claude/CLAUDE.md");
        boolean rootExists = Files.exists(rootAdapter);
        boolean nestedExists = Files.exists(nestedAdapter);
        if (rootExists || !nestedExists) {
            writeManagedBlock(rootAdapter, target, "claude", ".claude/skills/shaft-developer/SKILL.md",
                    generatedFiles, warnings);
        }
        if (nestedExists) {
            writeManagedBlock(nestedAdapter, target, "claude", "skills/shaft-developer/SKILL.md",
                    generatedFiles, warnings);
        }
    }

    private static void writeGeminiAdapter(
            Path destination,
            Path targetRoot,
            List<Path> generatedFiles) throws IOException {
        Path normalized = ShaftProjectService.safeDestination(destination, targetRoot);
        String current = Files.exists(normalized) ? Files.readString(normalized, StandardCharsets.UTF_8) : "";
        boolean alreadyImportsAgents = Arrays.stream(current.split("\\R", -1))
                .map(String::trim)
                .anyMatch(GEMINI_AGENTS_IMPORT::equals);
        if (alreadyImportsAgents) {
            return;
        }
        String newline = newline(current);
        String updated = current.isEmpty()
                ? GEMINI_AGENTS_IMPORT + newline
                : current + managedBlockSeparator(current, newline) + GEMINI_AGENTS_IMPORT + newline;
        writeChangedText(normalized, current, updated, generatedFiles);
    }

    private static String agentsRouterPath(Set<String> hosts) {
        if (hosts.stream().anyMatch(CANONICAL_SKILL_HOSTS::contains)) {
            return CANONICAL_ROUTER_PATH;
        }
        if (hosts.contains("grok")) {
            return GROK_ROUTER_PATH;
        }
        return OPENCODE_ROUTER_PATH;
    }

    private static void cleanupOwnedRetiredSkills(Path target) throws IOException {
        for (String relative : LEGACY_SKILL_CLEANUP_ROOTS) {
            Path root = unlinkedPath(target, relative);
            if (root == null || !Files.isDirectory(root)) {
                continue;
            }
            for (String name : RETIRED_SHAFT_SKILL_DIRECTORIES) {
                Path candidate = root.resolve(name);
                if (isOwnedRetiredShaftSkill(candidate, name)) {
                    deleteRecursively(candidate);
                }
            }
        }
    }

    private static @Nullable Path unlinkedPath(Path base, String relative) {
        Path current = base;
        for (Path part : Path.of(relative)) {
            current = current.resolve(part.toString());
            if (isLinkOrJunction(current)) {
                return null;
            }
        }
        return current;
    }

    private static boolean isOwnedRetiredShaftSkill(Path directory, String name) throws IOException {
        Path agents = directory.resolve("agents");
        Path skill = directory.resolve("SKILL.md");
        Path descriptor = agents.resolve("openai.yaml");
        if (isLinkOrJunction(directory) || isLinkOrJunction(agents)
                || isLinkOrJunction(skill) || isLinkOrJunction(descriptor)) {
            return false;
        }
        if (!Files.isDirectory(directory) || !Files.isRegularFile(skill) || !Files.isRegularFile(descriptor)) {
            return false;
        }
        return skillDeclaresName(skill, name);
    }

    private static boolean skillDeclaresName(Path skillFile, String name) throws IOException {
        for (String line : Files.readAllLines(skillFile, StandardCharsets.UTF_8)) {
            String trimmed = line.trim();
            if (trimmed.startsWith("name:") && name.equals(trimmed.substring("name:".length()).trim())) {
                return true;
            }
        }
        return false;
    }

    private static void deleteRecursively(Path root) throws IOException {
        if (isLinkOrJunction(root) || !Files.exists(root, LinkOption.NOFOLLOW_LINKS)) {
            return;
        }
        if (Files.isDirectory(root, LinkOption.NOFOLLOW_LINKS)) {
            List<Path> children = new ArrayList<>();
            try (var stream = Files.newDirectoryStream(root)) {
                for (Path child : stream) {
                    children.add(child);
                }
            }
            for (Path child : children) {
                if (isLinkOrJunction(child)) {
                    Files.deleteIfExists(child);
                } else {
                    deleteRecursively(child);
                }
            }
        }
        Files.deleteIfExists(root);
    }

    private static boolean isLinkOrJunction(Path path) {
        if (Files.isSymbolicLink(path)) {
            return true;
        }
        if (!isWindows()) {
            return false;
        }
        try {
            if (!Files.exists(path, LinkOption.NOFOLLOW_LINKS)) {
                return false;
            }
            return Files.readAttributes(path, BasicFileAttributes.class, LinkOption.NOFOLLOW_LINKS).isOther();
        } catch (IOException exception) {
            return true;
        }
    }

    private static boolean isWindows() {
        return System.getProperty("os.name", "").toLowerCase(Locale.ROOT).contains("win");
    }

    static boolean containsLinkOrJunction(Path path, Path root) {
        Path current = path.toAbsolutePath().normalize();
        Path boundary = root.toAbsolutePath().normalize();
        while (current != null && current.startsWith(boundary)) {
            if (isLinkOrJunction(current)) {
                return true;
            }
            if (current.equals(boundary)) {
                break;
            }
            current = current.getParent();
        }
        return false;
    }

    private static boolean writeGeneratedFile(
            Path destination,
            Path targetRoot,
            String content,
            String relativePath,
            Set<String> managedFiles,
            boolean overwrite,
            List<Path> generatedFiles,
            List<String> warnings) throws IOException {
        if (containsLinkOrJunction(destination, targetRoot)) {
            warnings.add("Refusing to write through a symlink or junction: " + destination);
            return false;
        }
        Path normalized = ShaftProjectService.safeDestination(destination, targetRoot);
        if (Files.exists(normalized) && !overwrite) {
            warnings.add("Skipped existing file (overwrite=false): " + normalized);
            return managedFiles.contains(relativePath);
        }
        if (Files.exists(normalized) && !managedFiles.contains(relativePath)) {
            warnings.add("Skipped unowned existing file: " + normalized);
            return false;
        }
        Path parent = normalized.getParent();
        if (parent != null) {
            Files.createDirectories(parent);
        }
        byte[] bytes = content.getBytes(StandardCharsets.UTF_8);
        if (Files.exists(normalized) && Arrays.equals(Files.readAllBytes(normalized), bytes)) {
            return true;
        }
        Files.write(normalized, bytes);
        generatedFiles.add(normalized);
        return true;
    }

    private static Set<String> managedSkillFiles(Path skillRoot, Path targetRoot, List<String> warnings)
            throws IOException {
        Path manifest = ShaftProjectService.safeDestination(skillRoot.resolve(SKILL_PACK_MANIFEST), targetRoot);
        if (!Files.exists(manifest)) {
            return new LinkedHashSet<>();
        }
        List<String> lines = Files.readAllLines(manifest, StandardCharsets.UTF_8);
        if (lines.isEmpty() || !SKILL_PACK_MANIFEST_HEADER.equals(lines.getFirst())) {
            warnings.add("Skipped unowned skill-pack manifest: " + manifest);
            return new LinkedHashSet<>();
        }
        Set<String> managed = new LinkedHashSet<>();
        for (String line : lines.subList(1, lines.size())) {
            Path relative = Path.of(line).normalize();
            if (!line.isBlank() && !relative.isAbsolute() && !relative.startsWith("..")) {
                managed.add(relative.toString().replace('\\', '/'));
            }
        }
        return managed;
    }

    private static void writeSkillPackManifest(
            Path skillRoot,
            Path targetRoot,
            Set<String> managedFiles,
            List<Path> generatedFiles,
            List<String> warnings) throws IOException {
        Path manifest = ShaftProjectService.safeDestination(skillRoot.resolve(SKILL_PACK_MANIFEST), targetRoot);
        if (Files.exists(manifest)) {
            List<String> lines = Files.readAllLines(manifest, StandardCharsets.UTF_8);
            if (lines.isEmpty() || !SKILL_PACK_MANIFEST_HEADER.equals(lines.getFirst())) {
                warnings.add("Skipped unowned skill-pack manifest: " + manifest);
                return;
            }
        }
        String body = managedFiles.stream().sorted().collect(Collectors.joining("\n"));
        String content = body.isEmpty()
                ? SKILL_PACK_MANIFEST_HEADER + "\n"
                : SKILL_PACK_MANIFEST_HEADER + "\n" + body + "\n";
        if (Files.exists(manifest) && content.equals(Files.readString(manifest, StandardCharsets.UTF_8))) {
            return;
        }
        Path parent = manifest.getParent();
        if (parent != null) {
            Files.createDirectories(parent);
        }
        Files.writeString(manifest, content, StandardCharsets.UTF_8);
        generatedFiles.add(manifest);
    }

    private static void writeSharedAgentsBlock(
            Path destination,
            Path targetRoot,
            String routerPath,
            List<Path> generatedFiles,
            List<String> warnings) throws IOException {
        Path normalized = ShaftProjectService.safeDestination(destination, targetRoot);
        String current = Files.exists(normalized) ? Files.readString(normalized, StandardCharsets.UTF_8) : "";
        if (agentsBlockMalformed(current)) {
            warnings.add("Skipped file with malformed managed block: " + normalized);
            return;
        }
        String newline = newline(current);
        String updated = collapseAgentsBlocks(current, managedBlock(SHARED_AGENTS_HOST, routerPath, newline), newline);
        writeChangedText(normalized, current, updated, generatedFiles);
    }

    private static void writeManagedBlock(
            Path destination,
            Path targetRoot,
            String host,
            String routerPath,
            List<Path> generatedFiles,
            List<String> warnings) throws IOException {
        Path normalized = ShaftProjectService.safeDestination(destination, targetRoot);
        String current = Files.exists(normalized) ? Files.readString(normalized, StandardCharsets.UTF_8) : "";
        if (malformedManagedBlock(current, host)) {
            warnings.add("Skipped file with malformed managed block: " + normalized);
            return;
        }
        String newline = newline(current);
        String block = managedBlock(host, routerPath, newline);
        String startMarker = managedBlockStart(host);
        int start = current.indexOf(startMarker);
        String updated = start < 0
                ? current + managedBlockSeparator(current, newline) + block
                : current.substring(0, start) + block
                + current.substring(current.indexOf(managedBlockEnd(host), start) + managedBlockEnd(host).length());
        writeChangedText(normalized, current, updated, generatedFiles);
    }

    private static void writeChangedText(Path destination, String current, String updated, List<Path> generatedFiles)
            throws IOException {
        if (current.equals(updated)) {
            return;
        }
        Path parent = destination.getParent();
        if (parent != null) {
            Files.createDirectories(parent);
        }
        Files.writeString(destination, updated, StandardCharsets.UTF_8);
        generatedFiles.add(destination);
    }

    private static boolean agentsBlockMalformed(String current) {
        if (malformedManagedBlock(current, SHARED_AGENTS_HOST)) {
            return true;
        }
        for (String host : ALL_AGENT_HOSTS) {
            if (malformedManagedBlock(current, host)) {
                return true;
            }
        }
        return false;
    }

    private static boolean malformedManagedBlock(String current, String host) {
        String startMarker = managedBlockStart(host);
        String endMarker = managedBlockEnd(host);
        int start = current.indexOf(startMarker);
        int end = current.indexOf(endMarker, Math.max(0, start + startMarker.length()));
        int anyEnd = current.indexOf(endMarker);
        boolean duplicate = start >= 0 && (current.indexOf(startMarker, start + startMarker.length()) >= 0
                || (end >= 0 && current.indexOf(endMarker, end + endMarker.length()) >= 0));
        return (start >= 0 && end < 0) || (start < 0 && anyEnd >= 0) || (anyEnd >= 0 && anyEnd < start) || duplicate;
    }

    private static String collapseAgentsBlocks(String current, String block, String newline) {
        List<ManagedSpan> spans = new ArrayList<>();
        collectAgentsSpan(current, SHARED_AGENTS_HOST, spans);
        for (String host : ALL_AGENT_HOSTS) {
            collectAgentsSpan(current, host, spans);
        }
        if (spans.isEmpty()) {
            return current + managedBlockSeparator(current, newline) + block;
        }
        spans.sort(Comparator.comparingInt(ManagedSpan::start));
        StringBuilder updated = new StringBuilder();
        int cursor = 0;
        boolean inserted = false;
        for (ManagedSpan span : spans) {
            updated.append(current, cursor, span.start());
            if (!inserted) {
                updated.append(block);
                inserted = true;
            }
            cursor = span.end();
        }
        updated.append(current.substring(cursor));
        return updated.toString();
    }

    private static void collectAgentsSpan(String current, String host, List<ManagedSpan> spans) {
        String startMarker = managedBlockStart(host);
        int start = current.indexOf(startMarker);
        if (start < 0) {
            return;
        }
        String endMarker = managedBlockEnd(host);
        int end = current.indexOf(endMarker, start + startMarker.length());
        if (end >= 0) {
            spans.add(new ManagedSpan(start, end + endMarker.length()));
        }
    }

    private static String managedBlock(String host, String routerPath, String newline) {
        String heading = SHARED_AGENTS_HOST.equals(host) ? "SHAFT" : "SHAFT " + titleCase(host);
        return managedBlockStart(host) + newline
                + "## " + heading + newline + newline
                + "Before any SHAFT task, read and follow [`shaft-developer`](" + routerPath + ") as the "
                + "mandatory router before using any other SHAFT skill or tool." + newline
                + managedBlockEnd(host);
    }

    private static String managedBlockStart(String host) {
        return "<!-- SHAFT-MANAGED:BEGIN shaft-developer:" + host + " -->";
    }

    private static String managedBlockEnd(String host) {
        return "<!-- SHAFT-MANAGED:END shaft-developer:" + host + " -->";
    }

    private static String newline(String content) {
        return content.contains("\r\n") ? "\r\n" : "\n";
    }

    private static String managedBlockSeparator(String content, String newline) {
        if (content.isEmpty() || content.endsWith(newline + newline)) {
            return "";
        }
        return content.endsWith(newline) ? newline : newline + newline;
    }

    private static Map<String, String> bundledSkillFiles() throws IOException {
        Map<String, String> files = new LinkedHashMap<>();
        for (String relativePath : bundledSkillFileNames()) {
            files.put(relativePath, readResourceText(skillResource(relativePath)));
        }
        return files;
    }

    private static String skillResource(String relativePath) {
        String normalizedPath = normalizedSkillRelativePath(relativePath);
        String resourceName = SHAFT_SKILLS_ROOT + "/" + normalizedPath;
        if (!Path.of(resourceName).normalize().startsWith(Path.of(SHAFT_SKILLS_ROOT))) {
            throw new IllegalArgumentException("Unsafe SHAFT skill resource: " + relativePath);
        }
        return resourceName;
    }

    private static List<String> bundledSkillFileNames() throws IOException {
        URL url = ShaftProjectService.resource(SHAFT_SKILLS_ROOT);
        try {
            if ("file".equalsIgnoreCase(url.getProtocol())) {
                Path source = Path.of(url.toURI());
                try (var files = Files.walk(source)) {
                    return files.filter(Files::isRegularFile)
                            .map(source::relativize)
                            .map(Path::toString)
                            .map(McpProjectAgentsHelper::normalizedSkillRelativePath)
                            .filter(McpProjectAgentsHelper::consumerSkillRelative)
                            .sorted()
                            .toList();
                }
            }
            if ("jar".equalsIgnoreCase(url.getProtocol())) {
                JarURLConnection connection = (JarURLConnection) url.openConnection();
                String prefix = connection.getEntryName() + "/";
                try (JarFile jar = connection.getJarFile()) {
                    Set<String> paths = new LinkedHashSet<>();
                    for (JarEntry entry : jar.stream().filter(candidate -> !candidate.isDirectory())
                            .filter(candidate -> candidate.getName().startsWith(prefix)).toList()) {
                        String remainder = normalizedSkillRelativePath(entry.getName().substring(prefix.length()));
                        if (consumerSkillRelative(remainder)) {
                            paths.add(remainder);
                        }
                    }
                    return paths.stream().sorted().toList();
                }
            }
            throw new IOException("Unsupported SHAFT skills resource protocol: " + url.getProtocol());
        } catch (IOException exception) {
            throw exception;
        } catch (Exception exception) {
            throw new IOException("SHAFT skills resources could not be read.", exception);
        }
    }

    private static String normalizedSkillRelativePath(String relativePath) {
        if (relativePath == null || relativePath.isBlank()) {
            throw new IllegalArgumentException("SHAFT skill resource path must not be blank.");
        }
        Path path = Path.of(relativePath).normalize();
        if (path.isAbsolute() || path.getNameCount() == 0 || path.startsWith("..")) {
            throw new IllegalArgumentException("Unsafe SHAFT skill resource: " + relativePath);
        }
        String normalized = path.toString().replace('\\', '/');
        if (normalized.equals(".") || normalized.startsWith("../") || normalized.contains(":")) {
            throw new IllegalArgumentException("Unsafe SHAFT skill resource: " + relativePath);
        }
        return normalized;
    }

    private static boolean consumerSkillRelative(String relativePath) {
        if ("skill-index.json".equals(relativePath)) {
            return true;
        }
        if (relativePath.startsWith("cache/") && relativePath.endsWith(".digest.json")
                && relativePath.indexOf('/', "cache/".length()) < 0) {
            return true;
        }
        if (!relativePath.startsWith(ROUTER_SKILL_NAME + "/")) {
            return false;
        }
        if (relativePath.startsWith("ce-pack/") || relativePath.startsWith("ce-addons/")
                || relativePath.contains("/ce-pack/") || relativePath.contains("/ce-addons/")) {
            return false;
        }
        String name = relativePath.substring(relativePath.lastIndexOf('/') + 1);
        return !CONSUMER_EXCLUDED_NAMES.contains(name);
    }

    private static String readResourceText(String resourceName) throws IOException {
        try (var input = ShaftProjectService.resource(resourceName).openStream()) {
            return new String(input.readAllBytes(), StandardCharsets.UTF_8);
        }
    }

    private static String titleCase(String skillName) {
        StringBuilder title = new StringBuilder();
        for (String word : skillName.split("-", -1)) {
            if (title.length() > 0) {
                title.append(' ');
            }
            title.append("mcp".equals(word)
                    ? "MCP"
                    : Character.toUpperCase(word.charAt(0)) + word.substring(1));
        }
        return title.toString();
    }
}
