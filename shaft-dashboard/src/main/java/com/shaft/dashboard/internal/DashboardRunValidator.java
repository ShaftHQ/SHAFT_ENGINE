package com.shaft.dashboard.internal;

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
 * and batch target normalization.
 */
public final class DashboardRunValidator {

    /** Strict allowlist for CLI arguments passed to {@link ProcessBuilder}. */
    public static final Pattern SAFE_CLI_ARG = Pattern.compile("^[A-Za-z0-9_./:=,@+# ()-]+$");
    /**
     * Strict non-shell allowlist for executable paths and command names at {@code argv[0]},
     * permitting Windows drive colons, backslashes, and 8.3 short-path tildes ({@code ~}) while
     * rejecting shell metacharacters, quotes, and control characters.
     */
    private static final Pattern SAFE_EXEC_PATH = Pattern.compile("^[A-Za-z0-9_./:\\\\~@+ ()-]+$");

    /** Strict allowlist for SHAFT properties profile names, tags, and identifiers. */
    public static final Pattern SAFE_TOKEN = Pattern.compile("^[A-Za-z0-9_.-]+$");

    /** Strict allowlist for Java class names. */
    public static final Pattern SAFE_CLASS = Pattern.compile("^[A-Za-z0-9_.$]+$");

    /** Strict allowlist for Java method names. */
    public static final Pattern SAFE_METHOD = Pattern.compile("^[A-Za-z0-9_]*$");

    /** Strict allowlist for simulator or AVD human names passed as single argv elements. */
    public static final Pattern SAFE_DEVICE_NAME = Pattern.compile("^[A-Za-z0-9_. ()-]+$");

    /** Strict allowlist for Git branch names returned or accepted by APIs. */
    public static final Pattern SAFE_BRANCH = Pattern.compile("^[A-Za-z0-9_./@-]+$");

    /** Maximum number of archives retained by {@code autoPruneKeep}. */
    public static final int MAX_AUTO_PRUNE_KEEP = 100;

    private static final Set<String> VALID_SCOPES = Set.of("all", "suite", "class", "group", "feature", "failed");
    private static final Set<String> VALID_PLATFORMS = Set.of("web", "api", "android", "ios", "desktop");
    private static final Set<String> VALID_BROWSERS = Set.of("", "chrome", "firefox", "edge", "safari");
    private static final Set<String> VALID_RUN_TYPES = Set.of("immediate", "regression", "nightly", "scheduled");
    private static final Set<String> VALID_TARGETS = Set.of("local", "browserstack", "saucelabs", "lambdatest", "grid");

    private DashboardRunValidator() {
        throw new IllegalStateException("Utility class");
    }

    /**
     * Checks that an executable path or command name at {@code argv[0]} contains only safe path
     * characters across POSIX and Windows (including {@code \}, drive {@code :}, and 8.3 {@code ~})
     * without parent-directory traversal or shell metacharacters.
     *
     * @param path candidate executable path or command name
     * @return {@code true} when safe to pass at {@code argv[0]}
     */
    public static boolean isSafeExecutablePath(@Nullable String path) {
        if (path == null || path.isBlank() || path.contains("..")
                || path.startsWith("\\\\") || path.startsWith("//")) {
            return false;
        }
        int firstColon = path.indexOf(':');
        if (firstColon >= 0) {
            if (firstColon != 1 || !Character.isLetter(path.charAt(0))
                    || path.length() < 3 || (path.charAt(2) != '\\' && path.charAt(2) != '/')
                    || path.indexOf(':', firstColon + 1) >= 0) {
                return false;
            }
        }
        return SAFE_EXEC_PATH.matcher(path).matches();
    }

    /**
     * Checks that every CLI argument conforms to the strict non-shell allowlist, validating
     * executable index {@code 0} with {@link #isSafeExecutablePath(String)} and remaining arguments
     * with {@link #SAFE_CLI_ARG}.
     *
     * @param args candidate command-line arguments
     * @return {@code true} when all arguments are safe
     */
    public static boolean areCliArgsSafe(List<String> args) {
        if (args.isEmpty()) {
            return true;
        }
        if (!isSafeExecutablePath(args.get(0))) {
            return false;
        }
        for (int i = 1; i < args.size(); i++) {
            String arg = args.get(i);
            if (arg == null || !SAFE_CLI_ARG.matcher(arg).matches()) {
                return false;
            }
        }
        return true;
    }

    /**
     * Validates and normalizes an execution scope.
     *
     * @param rawScope raw scope parameter
     * @return normalized scope name
     */
    public static String normalizeScope(@Nullable String rawScope) {
        String s = rawScope == null ? "all" : rawScope.trim().toLowerCase(Locale.ROOT);
        if (!VALID_SCOPES.contains(s)) {
            throw new IllegalArgumentException(
                    "Invalid testScope: " + s + " (expected all, suite, class, group, feature, or failed)");
        }
        return s;
    }

    /**
     * Validates and normalizes target platform.
     *
     * @param rawPlatform raw platform parameter
     * @return normalized platform name
     */
    public static String normalizePlatform(@Nullable String rawPlatform) {
        String p = rawPlatform == null ? "web" : rawPlatform.trim().toLowerCase(Locale.ROOT);
        if ("iphone".equals(p) || "ipad".equals(p) || "tvos".equals(p)) {
            return "ios";
        }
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
    public static String normalizeBrowser(@Nullable String rawBrowser) {
        String b = rawBrowser == null ? "" : rawBrowser.trim().toLowerCase(Locale.ROOT);
        if (!VALID_BROWSERS.contains(b)) {
            throw new IllegalArgumentException(
                    "Invalid browser: " + b + " (expected chrome, firefox, edge, or safari)");
        }
        return b;
    }

    /**
     * Validates and normalizes run type.
     *
     * @param rawRunType raw run type
     * @return normalized run type
     */
    public static String normalizeRunType(@Nullable String rawRunType) {
        String rt = rawRunType == null ? "immediate" : rawRunType.trim().toLowerCase(Locale.ROOT);
        if (!VALID_RUN_TYPES.contains(rt)) {
            throw new IllegalArgumentException("Invalid runType: " + rt);
        }
        return rt;
    }

    /**
     * Validates and normalizes execution target ({@code local}, {@code browserstack}, {@code saucelabs},
     * {@code lambdatest}, {@code grid}).
     *
     * @param rawTarget raw target name
     * @return normalized target identifier
     */
    public static String normalizeTarget(@Nullable String rawTarget) {
        String t = (rawTarget == null || rawTarget.isBlank())
                ? "local"
                : rawTarget.trim().toLowerCase(Locale.ROOT);
        if (!VALID_TARGETS.contains(t)) {
            throw new IllegalArgumentException("Invalid target: " + t);
        }
        return t;
    }

    /**
     * Validates {@code autoPruneKeep} in {@code [0..100]}.
     *
     * @param raw raw integer or string value
     * @return normalized keep count ({@code 0} disables pruning)
     */
    public static int normalizeAutoPruneKeep(@Nullable Object raw) {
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
     * Extracts a deduplicated list of safe batch suite/class/feature identifiers from {@code batchItems}.
     *
     * @param params request parameters
     * @return ordered list of safe identifiers
     */
    public static List<String> extractBatchItems(@Nullable Map<String, Object> params) {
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
    public static String detectBuildTool(Path repoRoot) {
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
     * @param osFamily normalized OS family
     * @return executable path or command name
     */
    public static String resolveMavenExecutable(Path repoRoot, String osFamily) {
        boolean win = "windows".equals(osFamily);
        Path wrapper = repoRoot.resolve(win ? "mvnw.cmd" : "mvnw");
        if (Files.isRegularFile(wrapper)) {
            return wrapper.toAbsolutePath().normalize().toString();
        }
        if (!win) {
            String resolved = HostEnvSupport.resolveExecutable(osFamily, "mvn");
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
    public static String resolveGradleExecutable(Path repoRoot, String osFamily) {
        boolean win = "windows".equals(osFamily);
        Path wrapper = repoRoot.resolve(win ? "gradlew.bat" : "gradlew");
        if (Files.isRegularFile(wrapper)) {
            return wrapper.toAbsolutePath().normalize().toString();
        }
        String resolved = HostEnvSupport.resolveExecutable(osFamily, "gradle");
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
     * Validates a command argument list: executable index {@code 0} against
     * {@link #isSafeExecutablePath(String)} and remaining arguments against {@link #SAFE_CLI_ARG}.
     *
     * @param rawArgs full command list including executable
     * @return validated copy of the command list
     */
    public static List<String> validateCommandArgs(List<String> rawArgs) {
        if (rawArgs.isEmpty()) {
            throw new IllegalArgumentException("Empty command argument list");
        }
        String exe = rawArgs.get(0);
        if (!isSafeExecutablePath(exe)) {
            throw new IllegalArgumentException("Rejected unsafe executable path: " + exe);
        }
        List<String> out = new ArrayList<>(rawArgs.size());
        out.add(exe);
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
    public static String formatCommand(List<String> args) {
        StringBuilder sb = new StringBuilder();
        for (int i = 0; i < args.size(); i++) {
            if (i > 0) {
                sb.append(' ');
            }
            sb.append(shellQuote(args.get(i)));
        }
        return sb.toString();
    }

    /**
     * Quotes a single argument for display when needed.
     *
     * @param s argument
     * @return quoted string
     */
    public static String shellQuote(String s) {
        if (s.matches("[A-Za-z0-9_./:=,@+-]+")) {
            return s;
        }
        return "\"" + s.replace("\"", "\\\"") + "\"";
    }
}
