package com.shaft.mcp;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.w3c.dom.Element;

import javax.xml.XMLConstants;
import javax.xml.parsers.DocumentBuilderFactory;

import java.net.URL;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.jar.JarEntry;
import java.util.jar.JarFile;
import java.util.jar.JarOutputStream;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assumptions.assumeTrue;

class ShaftProjectServiceTest {
    @TempDir
    Path temp;

    @Test
    void createProjectCopiesExampleAndAppliesGeneratorRules() throws Exception {
        ShaftProjectService service = new ShaftProjectService(
                McpWorkspacePolicy.of(temp),
                new FakeRunner(),
                temp.resolve("upgrade_to_modular_shaft.py"),
                List.of("python"));

        McpShaftProjectGenerationResult result = service.createProject(
                "generated",
                "TestNG",
                "api",
                "com.example",
                "shaft-api-testng",
                "1.2.3",
                "9.9.9",
                List.of("shaft-heal", "shaft-sikulix"),
                true,
                true,
                false);

        Path generated = temp.resolve("generated");
        String pom = Files.readString(generated.resolve("pom.xml"));
        assertEquals(generated, result.projectDirectory());
        assertEquals("shaft-testng-api", result.templateProject());
        assertTrue(pom.contains("<groupId>com.example</groupId>"));
        assertTrue(pom.contains("<artifactId>shaft-api-testng</artifactId>"));
        assertTrue(pom.contains("<version>1.2.3</version>"));
        assertTrue(pom.contains("<shaft.version>9.9.9</shaft.version>"));
        assertTrue(pom.contains("<artifactId>shaft-heal</artifactId>"));
        assertTrue(pom.contains("<artifactId>shaft-sikulix</artifactId>"));
        assertTrue(Files.exists(generated.resolve(".github/workflows/api.yml")));
        assertTrue(Files.exists(generated.resolve(".github/dependabot.yml")));
        for (String hook : List.of("pre-commit", "pre-push", "secret_guard.py")) {
            Path file = generated.resolve("tools/git-hooks/" + hook);
            assertTrue(Files.isRegularFile(file), hook);
            assertTrue(Files.isExecutable(file), hook);
        }
        assertTrue(Files.readString(generated.resolve("tools/git-hooks/pre-commit")).contains("WindowsApps"));
        assertTrue(Files.readString(generated.resolve("tools/git-hooks/pre-push")).contains("secret_guard.py\" --push"));
        assertTrue(Files.readString(generated.resolve(".gitignore")).contains("*allure*.html"));
        assertTrue(result.warnings().isEmpty(), String.valueOf(result.warnings()));
    }

    @Test
    void generatedProjectsUseOneShortenedIntellijTemplatePerSharedFile() throws Exception {
        ShaftProjectService service = new ShaftProjectService(
                McpWorkspacePolicy.of(temp),
                new FakeRunner(),
                temp.resolve("upgrade_to_modular_shaft.py"),
                List.of("python"),
                () -> "10.3.20260809");

        Path junit = service.createProject(
                "junit", "JUnit", "api", "com.example", "junit", "1.0.0", null,
                List.of(), false, false, true).projectDirectory();
        Path testng = service.createProject(
                "testng", "TestNG", "api", "com.example", "testng", "1.0.0", null,
                List.of(), false, false, true).projectDirectory();
        Path cucumber = service.createProject(
                "cucumber", "Cucumber", "web", "com.example", "cucumber", "1.0.0", null,
                List.of(), false, false, true).projectDirectory();

        assertIntellijRunTemplates(junit, Set.of("Application", "JUnit", "TestNG"));
        assertIntellijRunTemplates(testng, Set.of("Application", "JUnit", "TestNG"));
        assertIntellijRunTemplates(cucumber,
                Set.of("Application", "CucumberJavaRunConfigurationType", "JUnit", "TestNG"));
    }

    @Test
    void createProjectUsesDefaultShaftVersionFromResolver() throws Exception {
        AtomicBoolean resolverCalled = new AtomicBoolean();
        ShaftProjectService service = new ShaftProjectService(
                McpWorkspacePolicy.of(temp),
                new FakeRunner(),
                temp.resolve("upgrade_to_modular_shaft.py"),
                List.of("python"),
                () -> {
                    resolverCalled.set(true);
                    return "10.10.20260703";
                });

        service.createProject(
                "generated-default",
                "TestNG",
                "web",
                "com.example",
                "",
                "1.0.0",
                "",
                List.of(),
                false,
                false,
                true);

        Path generated = temp.resolve("generated-default");
        String pom = Files.readString(generated.resolve("pom.xml"));
        assertTrue(resolverCalled.get());
        assertTrue(pom.contains("<shaft.version>10.10.20260703</shaft.version>"));
    }

    @Test
    void generatedWebSamplesSearchExactTitleAndValidateArticlePage() throws Exception {
        ShaftProjectService service = new ShaftProjectService(
                McpWorkspacePolicy.of(temp),
                new FakeRunner(),
                temp.resolve("upgrade_to_modular_shaft.py"),
                List.of("python"),
                () -> "11.11.20260702");

        McpShaftProjectGenerationResult testngResult = service.createProject(
                "generated-web-ng",
                "TestNG",
                "web",
                "com.example",
                "",
                "1.0.0",
                null,
                List.of(),
                false,
                false,
                true);
        Path testngProject = testngResult.projectDirectory();
        String testngSample = Files.readString(
                testngProject.resolve("src/test/java/testPackage/TestClass.java"));
        assertFalse(testngSample.contains("firstSearchResult"));
        assertFalse(testngSample.contains("click(firstSearchResult)"));
        assertTrue(testngSample.contains("expectedResultTitle"));
        assertTrue(testngSample.contains("expectedResultText"));
        assertTrue(testngSample.contains("//a[@class='mw-logo']"));
        assertFalse(testngSample.contains("mw-logo-icon"));

        String testngData = Files.readString(
                testngProject.resolve("src/test/resources/testDataFiles/simpleJSON.json"));
        assertTrue(testngData.contains("\"searchQuery\": \"Software testing\""));
        assertTrue(testngData.contains("\"expectedResultTitle\": \"Software testing\""));
        assertFalse(testngData.contains("Software testing framework"));

        String testngProperties = Files.readString(
                testngProject.resolve("src/main/resources/properties/custom.properties"));
        assertTrue(testngProperties.contains("defaultElementIdentificationTimeout=20"));

        McpShaftProjectGenerationResult cucumberResult = service.createProject(
                "generated-web-cucumber",
                "Cucumber",
                "web",
                "com.example",
                "",
                "1.0.0",
                null,
                List.of(),
                false,
                false,
                true);
        String cucumberFlow = Files.readString(cucumberResult.projectDirectory()
                .resolve("src/test/resources/features/SampleFeatureFile.feature"));
        assertFalse(cucumberFlow.contains(
                "I Click the element found by \"xpath\": \"(//div[contains(@class,'mw-search-result-heading')])[1]//a\""));
        assertTrue(cucumberFlow.contains("I Type \"Software testing\" into the element found by \"id\": \"searchInput\""));
        assertTrue(cucumberFlow.contains("I Assert that the \"title\" attribute of the browser, contains \"Software testing\""));
        assertTrue(cucumberFlow.contains("I Assert that the \"text\" attribute of the browser, contains \"Software testing\""));
        assertTrue(cucumberFlow.contains("\"xpath\": \"//a[@class='mw-logo']\""));
        assertFalse(cucumberFlow.contains("mw-logo-icon"));

        String cucumberProperties = Files.readString(
                cucumberResult.projectDirectory().resolve("src/main/resources/properties/custom.properties"));
        assertTrue(cucumberProperties.contains("defaultElementIdentificationTimeout=20"));
    }

    @Test
    void initAgentsScaffoldsAllSupportedHostsWithDeduplicatedSiblingRedirectsAndDigests() throws Exception {
        ShaftProjectService service = new ShaftProjectService(
                McpWorkspacePolicy.of(temp),
                new FakeRunner(),
                temp.resolve("upgrade_to_modular_shaft.py"),
                List.of("python"));

        McpShaftProjectInitAgentsResult result = service.initAgents("all", "repo", false);

        Path repo = temp.resolve("repo");
        assertEquals(repo, result.targetDirectory());
        assertEquals("all", result.loop());
        assertTrue(result.warnings().isEmpty());
        String agents = Files.readString(repo.resolve("AGENTS.md"));
        assertHostAdapter(repo.resolve("AGENTS.md"), ".agents/skills/shaft-developer/SKILL.md");
        assertEquals(1, countOf(agents, "SHAFT-MANAGED:BEGIN"));
        assertTrue(agents.contains("SHAFT-MANAGED:BEGIN shaft-developer:agents"));
        assertEquals("@AGENTS.md\n", Files.readString(repo.resolve("GEMINI.md")));
        assertHostAdapter(repo.resolve("CLAUDE.md"), ".claude/skills/shaft-developer/SKILL.md");
        assertHostAdapter(repo.resolve(".github/copilot-instructions.md"),
                ".agents/skills/shaft-developer/SKILL.md");
        assertHostAdapter(repo.resolve(".windsurf/rules/shaft.md"), ".agents/skills/shaft-developer/SKILL.md");
        assertHostAdapter(repo.resolve(".clinerules/shaft.md"), ".agents/skills/shaft-developer/SKILL.md");
        assertHostAdapter(repo.resolve(".roo/rules/shaft.md"), ".agents/skills/shaft-developer/SKILL.md");
        assertHostAdapter(repo.resolve(".junie/guidelines.md"), ".agents/skills/shaft-developer/SKILL.md");
        assertHostAdapter(repo.resolve(".kiro/steering/shaft.md"), ".agents/skills/shaft-developer/SKILL.md");
        assertEquals(1, skillMarkdownCount(repo.resolve(".agents/skills")));
        assertTrue(Files.exists(repo.resolve(".agents/skills/shaft-developer/references/routing.md")));
        assertTrue(Files.exists(repo.resolve(".agents/skills/shaft-developer/references/sources.md")));
        assertTrue(Files.exists(repo.resolve(".agents/skills/shaft-developer/agents/openai.yaml")));
        assertTrue(Files.isRegularFile(repo.resolve(".agents/skills/skill-index.json")));
        assertTrue(Files.isRegularFile(repo.resolve(".agents/skills/cache/mcp-tool-schemas.digest.json")));
        assertTrue(Files.isRegularFile(repo.resolve(".agents/skills/cache/cli-commands.digest.json")));
        assertFalse(Files.exists(repo.resolve(".agents/skills/ce-pack")));
        assertFalse(Files.exists(repo.resolve(".agents/skills/ce-addons")));
        for (String siblingRoot : List.of(".claude/skills", ".grok/skills", ".opencode/skills")) {
            Path pointer = repo.resolve(siblingRoot).resolve("shaft-developer/SKILL.md");
            assertEquals(1, skillMarkdownCount(repo.resolve(siblingRoot)), siblingRoot);
            assertTrue(Files.isRegularFile(pointer), siblingRoot);
            List<String> lines = Files.readAllLines(pointer);
            assertTrue(lines.size() <= 10, siblingRoot + " lines=" + lines.size());
            assertTrue(Files.readString(pointer).contains(".agents/skills/shaft-developer/SKILL.md"), siblingRoot);
            assertFalse(Files.exists(repo.resolve(siblingRoot).resolve("shaft-developer/references")), siblingRoot);
        }
        assertFalse(Files.exists(repo.resolve(".github/instructions")));
        assertTrue(Files.readString(repo.resolve(".agents/skills/shaft-developer/SKILL.md"))
                .contains("name: shaft-developer"));
        assertFalse(Files.exists(repo.resolve(".codex")));
        assertFalse(Files.exists(repo.resolve("SHAFT-AGENTS.md")));

        // Verify overwrite prunes stale previously-managed sibling skill files and empty parent dirs.
        Path claudeSkills = repo.resolve(".claude/skills");
        Path staleSkill = claudeSkills.resolve("stale-skill/SKILL.md");
        Files.createDirectories(staleSkill.getParent());
        Files.writeString(staleSkill, "stale");
        Path manifestFile = claudeSkills.resolve(".shaft-mcp-managed-files");
        String existingManifest = Files.readString(manifestFile);
        Files.writeString(manifestFile, existingManifest + "stale-skill/SKILL.md\n");
        service.initAgents("all", "repo", true);
        assertFalse(Files.exists(staleSkill));
        assertFalse(Files.exists(staleSkill.getParent()));
    }

    @Test
    void bundledSkillsAreTheSingleShaftDeveloperEntrypointPlusDigests() throws Exception {
        URL resource = ShaftProjectService.class.getClassLoader().getResource("META-INF/shaft-mcp/shaft-skills");
        assertNotNull(resource);
        assertEquals("file", resource.getProtocol());
        Path root = Path.of(resource.toURI());
        assertEquals(1, skillMarkdownCount(root));
        assertTrue(Files.isRegularFile(root.resolve("shaft-developer/SKILL.md")));
        assertTrue(Files.isRegularFile(root.resolve("skill-index.json")));
        assertTrue(Files.isRegularFile(root.resolve("cache/mcp-tool-schemas.digest.json")));
        try (var paths = Files.walk(root)) {
            boolean contributorPack = paths.map(path -> path.toString().replace('\\', '/'))
                    .anyMatch(path -> path.contains("/ce-pack") || path.contains("/ce-addons"));
            assertFalse(contributorPack);
        }
    }

    @Test
    void initAgentsAcceptsAllCanonicalSkillHostsAndEmitsHostSpecificAdapters() throws Exception {
        ShaftProjectService service = projectService();
        for (String loop : List.of("cursor", "antigravity", "gemini", "copilot", "vscode",
                "windsurf", "cline", "roo", "junie", "kiro")) {
            service.initAgents(loop, loop + "-repo", false);
            Path repo = temp.resolve(loop + "-repo");
            assertTrue(Files.exists(repo.resolve(".agents/skills/shaft-developer/SKILL.md")), loop);
            assertTrue(Files.exists(repo.resolve(".agents/skills/skill-index.json")), loop);
            assertFalse(Files.exists(repo.resolve(".github/instructions")), loop);
            switch (loop) {
                case "vscode" -> {
                    assertHostAdapter(repo.resolve(".github/copilot-instructions.md"),
                            ".agents/skills/shaft-developer/SKILL.md");
                    assertFalse(Files.exists(repo.resolve("AGENTS.md")), loop);
                }
                case "copilot" -> {
                    assertHostAdapter(repo.resolve(".github/copilot-instructions.md"),
                            ".agents/skills/shaft-developer/SKILL.md");
                    assertHostAdapter(repo.resolve("AGENTS.md"), ".agents/skills/shaft-developer/SKILL.md");
                }
                case "gemini" -> {
                    assertHostAdapter(repo.resolve("AGENTS.md"), ".agents/skills/shaft-developer/SKILL.md");
                    assertEquals("@AGENTS.md\n", Files.readString(repo.resolve("GEMINI.md")));
                }
                case "windsurf" -> assertHostAdapter(repo.resolve(".windsurf/rules/shaft.md"),
                        ".agents/skills/shaft-developer/SKILL.md");
                case "cline" -> assertHostAdapter(repo.resolve(".clinerules/shaft.md"),
                        ".agents/skills/shaft-developer/SKILL.md");
                case "roo" -> assertHostAdapter(repo.resolve(".roo/rules/shaft.md"),
                        ".agents/skills/shaft-developer/SKILL.md");
                case "junie" -> assertHostAdapter(repo.resolve(".junie/guidelines.md"),
                        ".agents/skills/shaft-developer/SKILL.md");
                case "kiro" -> assertHostAdapter(repo.resolve(".kiro/steering/shaft.md"),
                        ".agents/skills/shaft-developer/SKILL.md");
                default -> {
                    assertHostAdapter(repo.resolve("AGENTS.md"), ".agents/skills/shaft-developer/SKILL.md");
                    assertEquals(1, countOf(Files.readString(repo.resolve("AGENTS.md")), "SHAFT-MANAGED:BEGIN"), loop);
                }
            }
        }
    }

    @Test
    void initAgentsDoesNotForceCodexWhenClaudeIsRequestedBesidePlainAgentsMd() throws Exception {
        ShaftProjectService service = projectService();
        Path repo = Files.createDirectories(temp.resolve("plain-agents"));
        Files.writeString(repo.resolve("AGENTS.md"), "# team notes\n");

        McpShaftProjectInitAgentsResult result = service.initAgents("claude", "plain-agents", false);

        assertEquals("# team notes\n", Files.readString(repo.resolve("AGENTS.md")));
        assertFalse(Files.exists(repo.resolve(".agents")));
        assertTrue(Files.exists(repo.resolve(".claude/skills/shaft-developer/SKILL.md")));
        assertTrue(Files.exists(repo.resolve(".claude/skills/shaft-developer/references/routing.md")));
        assertTrue(result.warnings().isEmpty());
    }

    @Test
    void initAgentsRemovesOwnedRetiredSkillsAndKeepsUnownedCustomSkills() throws Exception {
        ShaftProjectService service = projectService();
        Path repo = Files.createDirectories(temp.resolve("legacy-skills"));
        writeOwnedRetiredSkill(repo.resolve(".agents/skills/shaft-automated-test-authoring"),
                "shaft-automated-test-authoring");
        writeOwnedRetiredSkill(repo.resolve(".grok/skills/shaft-cli"), "shaft-cli");
        writeOwnedRetiredSkill(repo.resolve(".github/skills/writing-shaft-tests"), "writing-shaft-tests");
        writeOwnedRetiredSkill(repo.resolve(".github/instructions/shaft-cli"), "shaft-cli");
        Path custom = repo.resolve(".claude/skills/team-notes");
        Files.createDirectories(custom);
        Files.writeString(custom.resolve("SKILL.md"), "custom skill");

        service.initAgents("codex", "legacy-skills", true);

        assertFalse(Files.exists(repo.resolve(".agents/skills/shaft-automated-test-authoring")));
        assertFalse(Files.exists(repo.resolve(".grok/skills/shaft-cli")));
        assertFalse(Files.exists(repo.resolve(".github/skills/writing-shaft-tests")));
        assertFalse(Files.exists(repo.resolve(".github/instructions/shaft-cli")));
        assertEquals("custom skill", Files.readString(custom.resolve("SKILL.md")));
        assertTrue(Files.exists(repo.resolve(".agents/skills/shaft-developer/SKILL.md")));
    }

    @Test
    void initAgentsRefusesToOverwriteAManagedSkillThroughAnInRepoSymlink() throws Exception {
        ShaftProjectService service = projectService();
        service.initAgents("codex", "symlink-skill", true);
        Path repo = temp.resolve("symlink-skill");
        Path skills = repo.resolve(".agents/skills");
        Path skill = skills.resolve("shaft-developer/SKILL.md");
        Path sentinel = skills.resolve("NOTES.md");
        Files.writeString(sentinel, "sentinel-contents");
        Files.delete(skill);
        try {
            Files.createSymbolicLink(skill, sentinel);
        } catch (UnsupportedOperationException | SecurityException | java.io.IOException exception) {
            assumeTrue(false, "Symlink creation is unavailable: " + exception.getMessage());
            return;
        }

        McpShaftProjectInitAgentsResult result = service.initAgents("codex", "symlink-skill", true);

        assertEquals("sentinel-contents", Files.readString(sentinel));
        assertTrue(Files.isSymbolicLink(skill));
        assertTrue(result.warnings().stream().anyMatch(warning -> warning.contains("symlink or junction")),
                result.warnings().toString());
    }

    @Test
    void initAgentsRefusesToOverwriteAnInRepoAgentsSymlinkTarget() throws Exception {
        ShaftProjectService service = projectService();
        for (boolean overwrite : List.of(false, true)) {
            String directory = "agents-link-" + overwrite;
            Path repo = Files.createDirectories(temp.resolve(directory));
            Path notes = repo.resolve("NOTES.md");
            Files.writeString(notes, "sentinel-contents");
            Path agents = repo.resolve("AGENTS.md");
            try {
                Files.createSymbolicLink(agents, notes);
            } catch (UnsupportedOperationException | SecurityException | java.io.IOException exception) {
                assumeTrue(false, "Symlink creation is unavailable: " + exception.getMessage());
                return;
            }

            IllegalArgumentException refusal = assertThrows(IllegalArgumentException.class,
                    () -> service.initAgents("codex", directory, overwrite));

            assertTrue(refusal.getMessage().contains("symlink or junction"), refusal.getMessage());
            assertEquals("sentinel-contents", Files.readString(notes), directory);
            assertTrue(Files.isSymbolicLink(agents), directory);
        }
    }

    @Test
    void initAgentsUnlinksNestedRetiredSkillSymlinkWithoutDeletingItsTarget() throws Exception {
        ShaftProjectService service = projectService();
        Path repo = Files.createDirectories(temp.resolve("nested-link"));
        Path retired = repo.resolve(".github/instructions/shaft-cli");
        writeOwnedRetiredSkill(retired, "shaft-cli");
        Path secret = temp.resolve("outside-secret.txt");
        Files.writeString(secret, "do-not-delete");
        Path nested = retired.resolve("leak");
        try {
            Files.createSymbolicLink(nested, secret);
        } catch (UnsupportedOperationException | SecurityException | java.io.IOException exception) {
            assumeTrue(false, "Symlink creation is unavailable: " + exception.getMessage());
            return;
        }

        service.initAgents("codex", "nested-link", true);

        assertEquals("do-not-delete", Files.readString(secret));
        assertFalse(Files.exists(retired));
        assertFalse(Files.exists(nested));
    }

    @Test
    void initAgentsScaffoldsGrokLoopUnderGrokSkillsDirectory() throws Exception {
        ShaftProjectService service = projectService();

        McpShaftProjectInitAgentsResult result = service.initAgents("grok", "grok-repo", false);

        assertEquals("grok", result.loop());
        Path repo = temp.resolve("grok-repo");
        Path agents = repo.resolve("AGENTS.md");
        assertTrue(Files.exists(repo.resolve(".grok/skills/shaft-developer/SKILL.md")));
        assertTrue(Files.exists(repo.resolve(".grok/skills/skill-index.json")));
        assertHostAdapter(agents, ".grok/skills/shaft-developer/SKILL.md");
        assertTrue(Files.readString(agents).contains("SHAFT-MANAGED:BEGIN shaft-developer:agents"));
        assertFalse(Files.exists(repo.resolve(".agents")));
        assertFalse(Files.exists(repo.resolve("SHAFT-AGENTS.md")));
    }

    @Test
    void initAgentsPreservesUserAgentsProseOutsideGrokManagedBlock() throws Exception {
        ShaftProjectService service = projectService();
        Path repo = Files.createDirectories(temp.resolve("grok-prose"));
        Path agents = repo.resolve("AGENTS.md");
        Files.writeString(agents, "user owned grok notes\n");

        service.initAgents("grok", "grok-prose", false);

        String text = Files.readString(agents);
        assertTrue(text.startsWith("user owned grok notes"));
        assertHostAdapter(agents, ".grok/skills/shaft-developer/SKILL.md");
    }

    @Test
    void initAgentsRejectsUnsupportedLoop() {
        ShaftProjectService service = projectService();

        assertThrows(IllegalArgumentException.class, () -> service.initAgents("claude-desktop", "repo", false));
    }

    @Test
    void initAgentsRetainsTheOpenCodePublicLoopWithoutCreatingCodexFiles() throws Exception {
        ShaftProjectService service = projectService();

        McpShaftProjectInitAgentsResult result = service.initAgents("opencode", "opencode-repo", false);

        assertEquals("opencode", result.loop());
        Path repo = temp.resolve("opencode-repo");
        assertTrue(Files.exists(repo.resolve(".opencode/skills/shaft-developer/SKILL.md")));
        assertHostAdapter(repo.resolve("AGENTS.md"), ".opencode/skills/shaft-developer/SKILL.md");
        assertFalse(Files.exists(repo.resolve(".agents")));
        assertFalse(Files.exists(repo.resolve("SHAFT-AGENTS.md")));
    }

    @Test
    void initAgentsPreservesPreexistingClaudeTextAndUsesItsNestedAdapter() throws Exception {
        ShaftProjectService service = projectService();
        Path repo = Files.createDirectories(temp.resolve("claude-repo"));
        Path claudeDirectory = Files.createDirectories(repo.resolve(".claude"));
        Path adapter = claudeDirectory.resolve("CLAUDE.md");
        String userText = "# Team instructions\r\n\r\nKeep this exact text.\r\n";
        Files.writeString(adapter, userText);

        service.initAgents("claude", "claude-repo", false);

        String updated = Files.readString(adapter);
        assertTrue(updated.startsWith(userText));
        assertTrue(updated.contains("skills/shaft-developer/SKILL.md"));
        assertFalse(Files.exists(repo.resolve("CLAUDE.md")));
        assertTrue(Files.exists(repo.resolve(".claude/skills/shaft-developer/SKILL.md")));
    }

    @Test
    void initAgentsUpdatesEveryRecognizedExistingAdapterOnAMixedHostRepository() throws Exception {
        ShaftProjectService service = projectService();
        Path repo = Files.createDirectories(temp.resolve("mixed-repo"));
        Path agents = repo.resolve("AGENTS.md");
        Path claude = repo.resolve("CLAUDE.md");
        Path copilot = Files.createDirectories(repo.resolve(".github")).resolve("copilot-instructions.md");
        Files.writeString(agents, "codex user text\n"
                + "<!-- SHAFT-MANAGED:BEGIN shaft-developer:codex -->\nold\n"
                + "<!-- SHAFT-MANAGED:END shaft-developer:codex -->\n");
        Files.writeString(claude, "claude user text\n"
                + "<!-- SHAFT-MANAGED:BEGIN shaft-developer:claude -->\nold\n"
                + "<!-- SHAFT-MANAGED:END shaft-developer:claude -->\n");
        Files.writeString(copilot, "copilot user text\n"
                + "<!-- SHAFT-MANAGED:BEGIN shaft-developer:vscode -->\nold\n"
                + "<!-- SHAFT-MANAGED:END shaft-developer:vscode -->\n");

        service.initAgents("claude", "mixed-repo", false);

        assertTrue(Files.readString(agents).startsWith("codex user text"));
        assertTrue(Files.readString(claude).startsWith("claude user text"));
        assertTrue(Files.readString(copilot).startsWith("copilot user text"));
        assertHostAdapter(agents, ".agents/skills/shaft-developer/SKILL.md");
        assertEquals(1, countOf(Files.readString(agents), "SHAFT-MANAGED:BEGIN"));
        assertHostAdapter(claude, ".claude/skills/shaft-developer/SKILL.md");
        assertHostAdapter(copilot, ".agents/skills/shaft-developer/SKILL.md");
        assertTrue(Files.exists(repo.resolve(".agents/skills/shaft-developer/SKILL.md")));
        assertTrue(Files.exists(repo.resolve(".claude/skills/shaft-developer/SKILL.md")));
        assertFalse(Files.exists(repo.resolve(".claude/skills/shaft-developer/references")));
        assertFalse(Files.exists(repo.resolve(".github/instructions")));
        assertFalse(Files.exists(repo.resolve(".opencode")));
    }

    @Test
    void initAgentsIsByteIdempotentWhenRefreshed() throws Exception {
        ShaftProjectService service = projectService();
        Path repo = temp.resolve("idempotent-repo");

        service.initAgents("all", "idempotent-repo", true);
        Map<Path, byte[]> first = fileBytes(repo);
        service.initAgents("all", "idempotent-repo", true);
        Map<Path, byte[]> second = fileBytes(repo);

        assertEquals(first.keySet(), second.keySet());
        first.forEach((path, bytes) -> assertTrue(Arrays.equals(bytes, second.get(path)), path.toString()));
        String agents = Files.readString(repo.resolve("AGENTS.md"));
        String marker = "SHAFT-MANAGED:BEGIN shaft-developer:agents";
        assertEquals(agents.indexOf(marker), agents.lastIndexOf(marker));
        assertFalse(agents.contains("shaft-developer:codex"));
        assertFalse(agents.contains("shaft-developer:opencode"));
    }

    @Test
    void initAgentsDoesNotClobberAMalformedManagedBlock() throws Exception {
        ShaftProjectService service = projectService();
        Path repo = Files.createDirectories(temp.resolve("malformed-repo"));
        Path agents = repo.resolve("AGENTS.md");
        String malformed = "user text\n<!-- SHAFT-MANAGED:BEGIN shaft-developer:codex -->\nunfinished";
        Files.writeString(agents, malformed);

        McpShaftProjectInitAgentsResult result = service.initAgents("codex", "malformed-repo", true);

        assertEquals(malformed, Files.readString(agents));
        assertTrue(result.warnings().stream().anyMatch(warning -> warning.contains("malformed managed block")));
    }

    @Test
    void initAgentsNeverOverwritesAnUnownedSkillFile() throws Exception {
        ShaftProjectService service = projectService();
        Path repo = Files.createDirectories(temp.resolve("existing-repo"));
        Path adapter = repo.resolve("CLAUDE.md");
        Files.writeString(adapter, "custom instructions");
        Path skill = Files.createDirectories(repo.resolve(".claude/skills/shaft-developer"))
                .resolve("SKILL.md");
        Files.writeString(skill, "custom skill");

        McpShaftProjectInitAgentsResult result = service.initAgents("claude", "existing-repo", false);

        assertEquals("custom skill", Files.readString(skill));
        assertTrue(Files.readString(adapter).startsWith("custom instructions"));
        assertTrue(result.warnings().stream().anyMatch(warning -> warning.contains("shaft-developer")));

        McpShaftProjectInitAgentsResult refreshed = service.initAgents("claude", "existing-repo", true);

        assertEquals("custom skill", Files.readString(skill));
        assertTrue(refreshed.warnings().stream().anyMatch(warning -> warning.contains("unowned")));
        assertTrue(Files.readString(adapter).startsWith("custom instructions"));
    }

    @Test
    void initAgentsRefreshesAProvenanceTrackedSkillFile() throws Exception {
        ShaftProjectService service = projectService();

        service.initAgents("claude", "managed-repo", true);
        Path skill = temp.resolve("managed-repo/.claude/skills/shaft-developer/SKILL.md");
        Files.writeString(skill, "stale generated skill");

        service.initAgents("claude", "managed-repo", true);

        assertTrue(Files.readString(skill).contains("name: shaft-developer"));
    }

    @Test
    void initAgentsRejectsHostSkillDirectorySymlinkOutsideTheProject() throws Exception {
        ShaftProjectService service = projectService();
        Path repo = Files.createDirectories(temp.resolve("symlink-repo"));
        Path outside = Files.createDirectories(temp.resolve("outside-skills"));
        Path link = repo.resolve(".agents");
        try {
            Files.createSymbolicLink(link, outside);

            assertThrows(IllegalArgumentException.class, () -> service.initAgents("codex", "symlink-repo", true));
            assertFalse(Files.exists(outside.resolve("skills/shaft-developer/SKILL.md")));
        } catch (UnsupportedOperationException | SecurityException exception) {
            assumeTrue(false, "Symlink creation is unavailable: " + exception.getMessage());
        } catch (java.io.IOException exception) {
            assumeTrue(false, "Symlink creation failed: " + exception.getMessage());
        } finally {
            Files.deleteIfExists(link);
        }
    }

    @Test
    void initAgentsRejectsTargetTraversalWithoutWritingOutsideTheWorkspace() {
        ShaftProjectService service = projectService();

        assertThrows(IllegalArgumentException.class, () -> service.initAgents("codex", "../outside", true));
        assertFalse(Files.exists(temp.getParent().resolve("outside/AGENTS.md")));
    }

    @Test
    void nullableBoxedToolOverloadsDefaultSafelyWithoutNullPointerExceptions() throws Exception {
        FakeRunner runner = new FakeRunner();
        runner.result = new McpProcessRunner.ProcessResult(0, "ok", "", false);
        ShaftProjectService service = new ShaftProjectService(
                McpWorkspacePolicy.of(temp),
                runner,
                temp.resolve("upgrade_to_modular_shaft.py"),
                List.of("python"),
                () -> "10.4.20261211");

        McpShaftProjectGenerationResult created = service.createProject(
                "nullable-created", null, null, null, null, null, null, null,
                (Boolean) null, (Boolean) null, Boolean.TRUE);
        assertEquals("TestNG", created.runner());
        assertEquals("web", created.platform());
        assertTrue(Files.isRegularFile(created.pomPath()));

        McpShaftProjectInitAgentsResult agents = service.initAgents(null, "nullable-created", (Boolean) null);
        assertEquals("all", agents.loop());
        assertTrue(Files.isRegularFile(temp.resolve("nullable-created/GEMINI.md")));

        McpShaftProjectUpgradeResult upgraded = service.upgradeProject(
                "nullable-created", null, (Boolean) null, (Boolean) null,
                null, null, (Integer) null, (Boolean) null, (Boolean) null);
        assertTrue(upgraded.dryRun());
        assertEquals(0, upgraded.exitCode());
    }

    private static void assertIntellijRunTemplates(Path project, Set<String> expectedTypes) throws Exception {
        Path templateDirectory = project.resolve(".idea/runConfigurations");
        assertTrue(Files.isDirectory(templateDirectory), "Missing IntelliJ template directory: " + project);
        List<Path> templateFiles;
        try (var paths = Files.list(templateDirectory)) {
            templateFiles = paths.filter(path -> path.getFileName().toString().endsWith(".xml"))
                    .sorted()
                    .toList();
        }
        assertEquals(expectedTypes.size(), templateFiles.size(),
                "Each IntelliJ configuration template must have its own shared XML file");

        Set<String> actualTypes = new LinkedHashSet<>();
        for (Path templateFile : templateFiles) {
            DocumentBuilderFactory factory = DocumentBuilderFactory.newInstance();
            factory.setFeature(XMLConstants.FEATURE_SECURE_PROCESSING, true);
            factory.setAttribute(XMLConstants.ACCESS_EXTERNAL_DTD, "");
            factory.setAttribute(XMLConstants.ACCESS_EXTERNAL_SCHEMA, "");
            Element root = factory.newDocumentBuilder().parse(templateFile.toFile()).getDocumentElement();
            assertEquals("ProjectRunConfigurationManager", root.getAttribute("name"), templateFile.toString());
            var configurations = root.getElementsByTagName("configuration");
            assertEquals(1, configurations.getLength(),
                    "IntelliJ loads only the first configuration from each shared XML file: " + templateFile);
            Element configuration = (Element) configurations.item(0);
            assertEquals("true", configuration.getAttribute("default"), templateFile.toString());
            assertTrue(actualTypes.add(configuration.getAttribute("type")),
                    "Duplicate IntelliJ template type: " + configuration.getAttribute("type"));
            var shorteners = configuration.getElementsByTagName("shortenClasspath");
            assertEquals(1, shorteners.getLength(), templateFile.toString());
            assertEquals("ARGS_FILE", ((Element) shorteners.item(0)).getAttribute("name"), templateFile.toString());
        }
        assertEquals(expectedTypes, actualTypes);
    }

    private ShaftProjectService projectService() {
        return new ShaftProjectService(
                McpWorkspacePolicy.of(temp),
                new FakeRunner(),
                temp.resolve("upgrade_to_modular_shaft.py"),
                List.of("python"));
    }

    private static void writeOwnedRetiredSkill(Path directory, String name) throws Exception {
        Files.createDirectories(directory.resolve("agents"));
        Files.writeString(directory.resolve("SKILL.md"), "---\nname: " + name + "\n---\n");
        Files.writeString(directory.resolve("agents/openai.yaml"), "interface:\n  display_name: legacy\n");
    }

    private static int skillMarkdownCount(Path root) throws Exception {
        if (!Files.isDirectory(root)) {
            return 0;
        }
        try (var paths = Files.walk(root)) {
            return (int) paths.filter(path -> "SKILL.md".equals(path.getFileName().toString())).count();
        }
    }

    private static int countOf(String content, String needle) {
        int count = 0;
        int index = 0;
        while ((index = content.indexOf(needle, index)) >= 0) {
            count++;
            index += needle.length();
        }
        return count;
    }

    private static void assertHostAdapter(Path adapter, String routerPath) throws Exception {
        assertTrue(Files.exists(adapter));
        String content = Files.readString(adapter);
        assertTrue(content.contains("shaft-developer"));
        assertTrue(content.contains(routerPath));
        assertFalse(content.contains("act-as-shaft-dev"));
    }

    private static Map<Path, byte[]> fileBytes(Path root) throws Exception {
        Map<Path, byte[]> files = new LinkedHashMap<>();
        try (var paths = Files.walk(root)) {
            for (Path path : paths.filter(Files::isRegularFile).sorted().toList()) {
                files.put(root.relativize(path), Files.readAllBytes(path));
            }
        }
        return files;
    }

    @Test
    void archiveDestinationRejectsTraversalOutsideProjectDirectory() {
        Path project = temp.resolve("project");

        assertEquals(project.resolve("src/test/java/SampleTest.java").toAbsolutePath().normalize(),
                ShaftProjectService.safeArchiveDestination(project, "src/test/java/SampleTest.java"));
        assertThrows(IllegalArgumentException.class,
                () -> ShaftProjectService.safeArchiveDestination(project, "../pom.xml"));
        assertThrows(IllegalArgumentException.class,
                () -> ShaftProjectService.safeArchiveDestination(project, "src/../../pom.xml"));
        assertThrows(IllegalArgumentException.class,
                () -> ShaftProjectService.safeArchiveDestination(project, temp.resolve("pom.xml").toString()));
    }

    @Test
    void archiveExtractionRejectsTraversalAndAbsoluteEntriesWithoutWritingOutsideTheRoot() throws Exception {
        Path extractionRoot = Files.createDirectories(temp.resolve("extracted"));
        Path escaped = temp.resolve("escaped.txt");
        Path archive = temp.resolve("malicious.jar");
        try (JarOutputStream output = new JarOutputStream(Files.newOutputStream(archive))) {
            output.putNextEntry(new JarEntry("templates/safe-directory/"));
            output.closeEntry();
            output.putNextEntry(new JarEntry("templates/safe.txt"));
            output.write("safe".getBytes(java.nio.charset.StandardCharsets.UTF_8));
            output.closeEntry();
            output.putNextEntry(new JarEntry("templates/../escaped.txt"));
            output.write("malicious".getBytes(java.nio.charset.StandardCharsets.UTF_8));
            output.closeEntry();
        }

        try (JarFile jar = new JarFile(archive.toFile())) {
            assertThrows(IllegalArgumentException.class,
                    () -> ShaftProjectService.extractArchiveEntries(jar, "templates/", extractionRoot, true));
        }

        assertFalse(Files.exists(escaped));
        assertTrue(Files.isDirectory(extractionRoot.resolve("safe-directory")));
        assertTrue(Files.exists(extractionRoot.resolve("safe.txt")));
        assertThrows(IllegalArgumentException.class,
                () -> ShaftProjectService.safeArchiveDestination(extractionRoot,
                        temp.resolve("absolute-escape.txt").toAbsolutePath().toString()));
        assertFalse(Files.exists(temp.resolve("absolute-escape.txt")));
    }

    @Test
    void upgradeProjectRunsExistingScriptAndRequiresApprovalForMutation() throws Exception {
        Path project = Files.createDirectories(temp.resolve("current"));
        Files.writeString(project.resolve("pom.xml"), "<project/>");
        Path script = temp.resolve("upgrade_to_modular_shaft.py");
        Files.writeString(script, "# script");
        FakeRunner runner = new FakeRunner();
        runner.result = new McpProcessRunner.ProcessResult(0, "ok", "", false);
        ShaftProjectService service = new ShaftProjectService(
                McpWorkspacePolicy.of(temp),
                runner,
                script,
                List.of("python"));

        McpShaftProjectUpgradeResult result = service.upgradeProject(
                "current",
                "basic",
                true,
                false,
                "",
                "",
                0,
                false,
                false);

        assertEquals(0, result.exitCode());
        assertEquals(project, runner.workingDirectory);
        assertTrue(runner.commands.getFirst().contains(script.toString()));
        assertTrue(runner.commands.getFirst().contains("--dry-run"));
        assertTrue(runner.commands.getFirst().contains("--no-ai"));
        assertThrows(IllegalArgumentException.class, () -> service.upgradeProject(
                "current",
                "basic",
                false,
                false,
                "",
                "",
                0,
                false,
                false));
    }

    private static final class FakeRunner implements McpProcessRunner {
        private final List<List<String>> commands = new ArrayList<>();
        private Path workingDirectory;
        private ProcessResult result = new ProcessResult(0, "", "", false);

        @Override
        public ProcessResult run(
                List<String> command,
                Path workingDirectory,
                Map<String, String> environment,
                Duration timeout) {
            commands.add(command);
            this.workingDirectory = workingDirectory;
            return result;
        }

        @Override
        public Process start(List<String> command, Path workingDirectory, Map<String, String> environment) {
            throw new UnsupportedOperationException("No process starts in unit tests.");
        }
    }
}
