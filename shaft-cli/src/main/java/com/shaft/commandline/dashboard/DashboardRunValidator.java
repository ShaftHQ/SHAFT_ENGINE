package com.shaft.commandline.dashboard;

import org.jspecify.annotations.Nullable;

import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.regex.Pattern;

/**
 * Pure validation, strict CLI argument allowlisting, Maven/Gradle executable resolution,
 * and batch target normalization for {@link DashboardTestRunner}.
 */
final class DashboardRunValidator {

    /** Strict allowlist for CLI arguments passed to {@link ProcessBuilder}. */
    static final Pattern SAFE_CLI_ARG = Pattern.compile("^[A-Za-z0-9_./:=,@+# ()-]+$");

    /** Strict allowlist for SHAFT properties profile names and branch names. */
    static final Pattern SAFE_TOKEN = Pattern.compile("^[A-Za-z0-9_.-]+$");

    /** Strict allowlist for Java class names. */
    static final Pattern SAFE_CLASS = Pattern.compile("^[A-Za-z0-9_.$]+$");

    /** Strict allowlist for Java method names. */
    static final Pattern SAFE_METHOD = Pattern.compile("^[A-Za-z0-9_]*$");

    /** Maximum number of archives retained by {@code autoPruneKeep}. */
    static final int MAX_AUTO_PRUNE_KEEP = 100;

    private static final Set<String> VALID_SCOPES = Set.of("all", "suite", "class", "group", "failed");
    private static final Set<String> VALID_PLATFORMS = Set.of("web", "api", "android", "ios", "desktop");
    private static final Set<String> VALID_BROWSERS = Set.of("", "chrome", "firefox", "edge", "safari");
    private static final Set<String> VALID_RUN_TYPES = Set.of("immediate", "regression", "nightly");

    private DashboardRunValidator() {
        throw new IllegalStateException("Utility class");
    }

    /**
     * Checks that every CLI argument conforms to the strict non-shell allowlist.
     *
     * @param args candidate command-line arguments
     * @return {@code true} when all arguments are safe
     */
    static boolean areCliArgsSafe(List<String> args) {
        for (String arg : args) {
            if (arg == null || !SAFE_CLI_ARG.matcher(arg).matches()) {
                return false;
            }
        }
        return true;
    }

    /**
     * Validates and normalizes an execution scope ({@code all}, {@code suite}, {@code class}, {@code group}, {@code failed}).
     *
     * @param rawScope raw scope parameter
     * @return normalized scope name
     */
    static String normalizeScope(@Nullable String rawScope) {
        String s = rawScope == null ? "all" : rawScope.trim().toLowerCase(Locale.ROOT);
        if (!VALID_SCOPES.contains(s)) {
            throw new IllegalArgumentException("Invalid testScope: " + s + " (expected all, suite, class, group, or failed)");
        }
        return s;
    }

    /**
     * Validates and normalizes target platform ({@code web}, {@code api}, {@code android}, {@code ios}, {@code desktop}).
     *
     * @param rawPlatform raw platform parameter
     * @return normalized platform name
     */
    static String normalizePlatform(@Nullable String rawPlatform) {
        String p = rawPlatform == null ? "web" : rawPlatform.trim().toLowerCase(Locale.ROOT);
        if (!VALID_PLATFORMS.contains(p)) {
            throw new IllegalArgumentException("Invalid targetPlatform: " + p);
        }
        return p;
    }

    /**
     * Validates and normalizes browser choice.
     *
     * @param rawBrowser raw browser name
     * @return normalized browser name (or empty string)
     */
    static String normalizeBrowser(@Nullable String rawBrowser) {
        String b = rawBrowser == null ? "" : rawBrowser.trim().toLowerCase(Locale.ROOT);
        if (!VALID_BROWSERS.contains(b)) {
            throw new IllegalArgumentException("Invalid browser: " + b + " (expected chrome, firefox, edge, or safari)");
        }
        return b;
    }

    /**
     * Validates and normalizes run type ({@code immediate}, {@code regression}, {@code nightly}).
     *
     * @param rawRunType raw run type
     * @return normalized run type
     */
    static String normalizeRunType(@Nullable String rawRunType) {
        String rt = rawRunType == null ? "immediate" : rawRunType.trim().toLowerCase(Locale.ROOT);
        if (!VALID_RUN_TYPES.contains(rt)) {
            throw new IllegalArgumentException("Invalid runType: " + rt);
        }
        return rt;
    }

    /**
     * Validates {@code autoPruneKeep} in {@code [0..100]}.
     *
     * @param raw raw integer or string value
     * @return normalized keep count ({@code 0} disables pruning)
     */
    static int normalizeAutoPruneKeep(@Nullable Object raw) {
        if (raw == null) {
            return 0;
        }
        int val = parseKeepValue(raw);
        if (val < 0 || val > MAX_AUTO_PRUNE_KEEP) {
            throw new IllegalArgumentException("autoPruneKeep must be between 0 and " + MAX_AUTO_PRUNE_KEEP);
        }
        return val;
    }

    private static int parseKeepValue(Object raw) {
        if (raw instanceof Number n) {
            return n.intValue();
        }
        String s = String.valueOf(raw).trim();
        if (s.isEmpty()) {
            return 0;
        }
        try {
            return Integer.parseInt(s);
        } catch (NumberFormatException e) {
            throw new IllegalArgumentException(
                    "autoPruneKeep must be an integer between 0 and " + MAX_AUTO_PRUNE_KEEP, e);
        }
    }

    /**
     * Extracts a deduplicated list of safe batch suite/class identifiers from {@code batchItems}.
     *
     * @param params request parameters
     * @return ordered list of safe identifiers
     */
    static List<String> extractBatchItems(@Nullable Map<String, Object> params) {
        Object raw = params == null ? null : params.get("batchItems");
        if (!(raw instanceof List<?> list)) {
            return List.of();
        }
        Set<String> unique = new LinkedHashSet<>();
        for (Object item : list) {
            if (item == null) {
                continue;
            }
            String clean = String.valueOf(item).trim();
            if (!clean.isEmpty() && !clean.contains("..") && SAFE_CLI_ARG.matcher(clean).matches()) {
                unique.add(clean);
            }
        }
        return new ArrayList<>(unique);
    }

    /**
     * Resolves the build tool ({@code maven}, {@code gradle}, or {@code none}) under {@code repoRoot}.
     *
     * @param repoRoot repository root path
     * @return detected build tool identifier
     */
    static String detectBuildTool(Path repoRoot) {
        if (Files.isRegularFile(repoRoot.resolve("pom.xml"))) {
            return "maven";
        }
        if (Files.isRegularFile(repoRoot.resolve("gradlew"))
                || Files.isRegularFile(repoRoot.resolve("gradlew.bat"))
                || Files.isRegularFile(repoRoot.resolve("build.gradle"))
                || Files.isRegularFile(repoRoot.resolve("build.gradle.kts"))) {
            return "gradle";
        }
        return "none";
    }

    /**
     * Resolves the executable path for Maven ({@code mvnw} wrapper first, then {@code mvn} on PATH).
     *
     * @param repoRoot repository root
     * @param osFamily normalized OS family ({@code windows}, {@code macos}, {@code linux})
     * @return executable path or command name
     */
    static String resolveMavenExecutable(Path repoRoot, String osFamily) {
        boolean win = "windows".equals(osFamily);
        Path wrapper = repoRoot.resolve(win ? "mvnw.cmd" : "mvnw");
        if (Files.isRegularFile(wrapper)) {
            return wrapper.toAbsolutePath().normalize().toString();
        }
        if (!win) {
            String resolved = DashboardSystemProbe.resolveExecutable(osFamily, "mvn");
            return resolved != null ? resolved : "mvn";
        }
        return resolveWindowsMaven();
    }

    /**
     * Resolves the executable path for Gradle ({@code gradlew} wrapper first, then {@code gradle}).
     *
     * @param repoRoot repository root
     * @param osFamily normalized OS family
     * @return executable path or command name
     */
    static String resolveGradleExecutable(Path repoRoot, String osFamily) {
        boolean win = "windows".equals(osFamily);
        Path wrapper = repoRoot.resolve(win ? "gradlew.bat" : "gradlew");
        if (Files.isRegularFile(wrapper)) {
            return wrapper.toAbsolutePath().normalize().toString();
        }
        String resolved = DashboardSystemProbe.resolveExecutable(osFamily, "gradle");
        if (resolved != null) {
            return resolved;
        }
        return win ? "gradle.bat" : "gradle";
    }

    private static String resolveWindowsMaven() {
        String pathEnv = System.getenv("PATH");
        if (pathEnv != null) {
            String found = searchBinNames(pathEnv.split(Pattern.quote(System.getProperty("path.separator", ";")), -1));
            if (found != null) {
                return found;
            }
        }
        for (String env : List.of("MAVEN_HOME", "M2_HOME")) {
            String home = System.getenv(env);
            if (home != null && !home.isBlank()) {
                String found = searchBinNames(new String[]{Paths.get(home, "bin").toString()});
                if (found != null) {
                    return found;
                }
            }
        }
        return "mvn.cmd";
    }

    private static @Nullable String searchBinNames(String[] dirs) {
        for (String dir : dirs) {
            if (dir.isBlank()) {
                continue;
            }
            Path base = Paths.get(dir);
            for (String name : List.of("mvn.cmd", "mvn.bat", "mvn.exe")) {
                Path candidate = base.resolve(name);
                if (Files.isRegularFile(candidate)) {
                    return candidate.toString();
                }
            }
        }
        return null;
    }

    /**
     * Validates a command argument list against {@link #SAFE_CLI_ARG} (excluding executable index 0).
     *
     * @param rawArgs full command list including executable
     * @return validated copy of the command list
     */
    static List<String> validateCommandArgs(List<String> rawArgs) {
        if (rawArgs.isEmpty()) {
            throw new IllegalArgumentException("Empty command argument list");
        }
        List<String> out = new ArrayList<>(rawArgs.size());
        out.add(rawArgs.get(0));
        for (int i = 1; i < rawArgs.size(); i++) {
            String arg = rawArgs.get(i);
            if (arg == null || !SAFE_CLI_ARG.matcher(arg).matches()) {
                throw new IllegalArgumentException("Rejected unsafe CLI argument: " + arg);
            }
            out.add(arg);
        }
        return out;
    }

    /**
     * Formats a command list for display in the UI and previews.
     *
     * @param args command argument list
     * @return human-readable shell-quoted command string
     */
    static String formatCommand(List<String> args) {
        StringBuilder sb = new StringBuilder();
        for (int i = 0; i < args.size(); i++) {
            if (i > 0) {
                sb.append(' ');
            }
            sb.append(shellQuote(args.get(i)));
        }
        return sb.toString();
    }

    static String shellQuote(String s) {
        if (s.matches("[A-Za-z0-9_./:=,-]+")) {
            return s;
        }
        return "\"" + s.replace("\"", "\\\"") + "\"";
    }
}
