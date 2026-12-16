package com.shaft.dashboard.internal;

import org.jspecify.annotations.Nullable;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.AtomicMoveNotSupportedException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.nio.file.StandardCopyOption;
import java.nio.file.attribute.PosixFilePermission;
import java.nio.file.attribute.PosixFilePermissions;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.stream.Stream;

/**
 * Cross-OS GUI/Finder environment discovery for {@code JAVA_HOME}, {@code ANDROID_HOME},
 * {@code ANDROID_SDK_ROOT}, semver-sorted {@code cmdline-tools}, NVM/Volta/asdf/mise/rbenv,
 * Homebrew paths, and UTF-8 locale defaults.
 */
public final class HostEnvSupport {

    private static final Pattern VERSION_PART = Pattern.compile("\\d+");
    private static final Set<PosixFilePermission> OWNER_READ_WRITE =
            PosixFilePermissions.fromString("rw-------");

    private HostEnvSupport() {
        throw new IllegalStateException("Utility class");
    }

    /**
     * Detects normalized OS family ({@code windows}, {@code macos}, or {@code linux}).
     *
     * @return OS family identifier
     */
    public static String detectOsFamily() {
        String os = System.getProperty("os.name", "").toLowerCase(Locale.ROOT);
        if (os.contains("win")) {
            return "windows";
        }
        if (os.contains("mac") || os.contains("darwin")) {
            return "macos";
        }
        return "linux";
    }

    /**
     * Detects normalized CPU architecture ({@code arm64}, {@code x86_64}, or raw {@code os.arch}).
     *
     * @return architecture identifier
     */
    public static String detectArch() {
        String arch = System.getProperty("os.arch", "").toLowerCase(Locale.ROOT);
        if (arch.contains("aarch64") || arch.contains("arm64")) {
            return "arm64";
        }
        if (arch.contains("64")) {
            return "x86_64";
        }
        return arch;
    }

    /**
     * Resolves an executable on enhanced PATH and standard OS tool directories.
     *
     * @param osFamily OS family
     * @param binary   base binary name
     * @return executable path string or {@code null}
     */
    public static @Nullable String resolveExecutable(String osFamily, String binary) {
        return resolveExecutable(osFamily, binary, System.getenv(),
                System.getProperty("user.home", ""), System.getProperty("java.home", ""));
    }

    /**
     * Resolves an executable using explicit environment, user home, and JVM home.
     *
     * @param osFamily       OS family
     * @param binary         base binary name
     * @param env            environment variables
     * @param userHome       user home path
     * @param currentJvmHome current JVM home path
     * @return executable path string or {@code null}
     */
    public static @Nullable String resolveExecutable(
            String osFamily,
            String binary,
            Map<String, String> env,
            String userHome,
            String currentJvmHome) {
        boolean win = "windows".equals(osFamily);
        List<String> candidates = win
                ? List.of(binary + ".exe", binary + ".cmd", binary + ".bat", binary)
                : List.of(binary);
        Path androidSdk = resolveAndroidSdk(osFamily, env, userHome);
        Path javaHome = resolveJavaHome(osFamily, env, userHome, currentJvmHome);
        String enhanced = buildEnhancedPath(osFamily, env.get("PATH"), userHome, androidSdk, javaHome);
        String sep = win ? ";" : ":";
        for (String dir : enhanced.split(Pattern.quote(sep), -1)) {
            if (dir.isBlank()) {
                continue;
            }
            Path base = Paths.get(dir);
            for (String name : candidates) {
                Path p = base.resolve(name);
                if (Files.isRegularFile(p) && (win || Files.isExecutable(p))) {
                    return p.toString();
                }
            }
        }
        return null;
    }

    /**
     * Builds enriched environment variables for child subprocesses without overwriting valid user values.
     *
     * @param osFamily OS family
     * @return environment override map
     */
    public static Map<String, String> buildChildEnv(String osFamily) {
        return buildChildEnv(osFamily, System.getenv(),
                System.getProperty("user.home", ""), System.getProperty("java.home", ""));
    }

    /**
     * Builds enriched environment variables using explicit base env, user home, and current JVM home.
     *
     * @param osFamily       OS family
     * @param baseEnv        existing environment map
     * @param userHome       user home directory
     * @param currentJvmHome current JVM home
     * @return enriched environment override map
     */
    public static Map<String, String> buildChildEnv(
            String osFamily, Map<String, String> baseEnv, String userHome, String currentJvmHome) {
        Map<String, String> env = new LinkedHashMap<>();
        Path javaHome = resolveJavaHome(osFamily, baseEnv, userHome, currentJvmHome);
        if (javaHome != null && !hasValidDirEnv(baseEnv, "JAVA_HOME")) {
            env.put("JAVA_HOME", javaHome.toString());
        }
        Path sdk = resolveAndroidSdk(osFamily, baseEnv, userHome);
        if (sdk != null) {
            if (!hasValidDirEnv(baseEnv, "ANDROID_HOME")) {
                env.put("ANDROID_HOME", sdk.toString());
            }
            if (!hasValidDirEnv(baseEnv, "ANDROID_SDK_ROOT")) {
                env.put("ANDROID_SDK_ROOT", sdk.toString());
            }
        }
        if (isBlank(baseEnv.get("PYTHONUTF8"))) {
            env.put("PYTHONUTF8", "1");
        }
        if (!"windows".equals(osFamily)) {
            if (isBlank(baseEnv.get("LANG"))) {
                env.put("LANG", "en_US.UTF-8");
            }
            if (isBlank(baseEnv.get("LC_ALL"))) {
                env.put("LC_ALL", "en_US.UTF-8");
            }
        }
        env.put("PATH", buildEnhancedPath(osFamily, baseEnv.get("PATH"), userHome, sdk, javaHome));
        return env;
    }

    /**
     * Builds an enhanced PATH string including Homebrew, NVM, Volta, asdf, mise, rbenv, and Android SDK dirs.
     *
     * @param osFamily   OS family
     * @param basePath   existing PATH value
     * @param userHome   user home directory
     * @param androidSdk resolved Android SDK path
     * @return enhanced PATH string
     */
    public static String buildEnhancedPath(
            String osFamily, @Nullable String basePath, String userHome, @Nullable Path androidSdk) {
        return buildEnhancedPath(osFamily, basePath, userHome, androidSdk, null);
    }

    /**
     * Builds an enhanced PATH string with explicit {@code JAVA_HOME}.
     *
     * @param osFamily   OS family
     * @param basePath   existing PATH value
     * @param userHome   user home directory
     * @param androidSdk resolved Android SDK path
     * @param javaHome   resolved JDK home path
     * @return enhanced PATH string
     */
    public static String buildEnhancedPath(
            String osFamily,
            @Nullable String basePath,
            String userHome,
            @Nullable Path androidSdk,
            @Nullable Path javaHome) {
        LinkedHashSet<String> dirs = new LinkedHashSet<>();
        if (javaHome != null) {
            dirs.add(javaHome.resolve("bin").toString());
        }
        addOsStandardBins(osFamily, dirs);
        addAndroidSdkBins(androidSdk, dirs);
        addUserToolchainBins(osFamily, userHome, dirs);
        String sep = "windows".equals(osFamily) ? ";" : ":";
        if (basePath != null && !basePath.isBlank()) {
            for (String entry : basePath.split(Pattern.quote(sep), -1)) {
                if (!entry.isBlank()) {
                    dirs.add(entry.trim());
                }
            }
        }
        if (!"windows".equals(osFamily)) {
            dirs.add("/usr/bin");
            dirs.add("/bin");
            dirs.add("/usr/sbin");
            dirs.add("/sbin");
        }
        return String.join(sep, dirs);
    }

    private static void addOsStandardBins(String osFamily, Set<String> dirs) {
        if ("macos".equals(osFamily)) {
            dirs.add("/opt/homebrew/bin");
            dirs.add("/opt/homebrew/sbin");
            dirs.add("/opt/homebrew/opt/ruby/bin");
            dirs.add("/usr/local/bin");
            dirs.add("/usr/local/sbin");
        } else if ("linux".equals(osFamily)) {
            dirs.add("/usr/local/bin");
            dirs.add("/usr/local/sbin");
        }
    }

    private static void addAndroidSdkBins(@Nullable Path androidSdk, Set<String> dirs) {
        if (androidSdk == null) {
            return;
        }
        dirs.add(androidSdk.resolve("platform-tools").toString());
        dirs.add(androidSdk.resolve("emulator").toString());
        Path cmdlineTools = androidSdk.resolve("cmdline-tools");
        Path latestBin = cmdlineTools.resolve("latest").resolve("bin");
        if (Files.isDirectory(latestBin)) {
            dirs.add(latestBin.toString());
        }
        if (Files.isDirectory(cmdlineTools)) {
            for (Path verDir : listSubdirsSortedBySemverDesc(cmdlineTools)) {
                if (!"latest".equals(DashboardJson.fileNameOf(verDir))) {
                    Path bin = verDir.resolve("bin");
                    if (Files.isDirectory(bin)) {
                        dirs.add(bin.toString());
                    }
                }
            }
        }
    }

    private static void addUserToolchainBins(String osFamily, String userHome, Set<String> dirs) {
        if (userHome.isBlank() || "windows".equals(osFamily)) {
            return;
        }
        Path home = Paths.get(userHome);
        Path nvmNode = home.resolve(".nvm/versions/node");
        if (Files.isDirectory(nvmNode)) {
            for (Path verDir : listSubdirsSortedBySemverDesc(nvmNode)) {
                Path bin = verDir.resolve("bin");
                if (Files.isDirectory(bin)) {
                    dirs.add(bin.toString());
                }
            }
        }
        dirs.add(home.resolve(".volta/bin").toString());
        dirs.add(home.resolve(".asdf/shims").toString());
        dirs.add(home.resolve(".local/share/mise/shims").toString());
        dirs.add(home.resolve(".rbenv/shims").toString());
        dirs.add(home.resolve(".rbenv/bin").toString());
        dirs.add(home.resolve(".npm-global/bin").toString());
        dirs.add(home.resolve(".local/bin").toString());
    }

    /**
     * Resolves {@code ANDROID_HOME} or {@code ANDROID_SDK_ROOT} using env vars or standard OS roots.
     *
     * @param osFamily OS family
     * @return resolved SDK directory or {@code null}
     */
    public static @Nullable Path resolveAndroidSdk(String osFamily) {
        return resolveAndroidSdk(osFamily, System.getenv(), System.getProperty("user.home", ""));
    }

    /**
     * Resolves Android SDK path using explicit environment and user home.
     *
     * @param osFamily OS family
     * @param env      environment map
     * @param userHome user home directory
     * @return resolved SDK directory or {@code null}
     */
    public static @Nullable Path resolveAndroidSdk(String osFamily, Map<String, String> env, String userHome) {
        Path fromEnv = resolveAndroidSdkFromEnv(env);
        if (fromEnv != null) {
            return fromEnv;
        }
        if ("windows".equals(osFamily)) {
            Path winSdk = resolveWindowsLocalAppDataSdk(env);
            if (winSdk != null) {
                return winSdk;
            }
        }
        return resolveDefaultAndroidSdk(osFamily, userHome);
    }

    private static @Nullable Path resolveAndroidSdkFromEnv(Map<String, String> env) {
        for (String key : List.of("ANDROID_HOME", "ANDROID_SDK_ROOT")) {
            String val = env.get(key);
            if (val != null && !val.isBlank()) {
                Path p = Paths.get(val.trim());
                if (Files.isDirectory(p)) {
                    return p;
                }
            }
        }
        return null;
    }

    private static @Nullable Path resolveWindowsLocalAppDataSdk(Map<String, String> env) {
        String localAppData = env.get("LOCALAPPDATA");
        if (localAppData == null || localAppData.isBlank()) {
            return null;
        }
        Path p = Paths.get(localAppData.trim(), "Android", "Sdk");
        return Files.isDirectory(p) ? p : null;
    }

    private static @Nullable Path resolveDefaultAndroidSdk(String osFamily, String userHome) {
        if (userHome.isBlank()) {
            return null;
        }
        Path candidate = switch (osFamily) {
            case "macos" -> Paths.get(userHome, "Library", "Android", "sdk");
            case "windows" -> Paths.get(userHome, "AppData", "Local", "Android", "Sdk");
            default -> Paths.get(userHome, "Android", "Sdk");
        };
        return Files.isDirectory(candidate) ? candidate : null;
    }

    /**
     * Resolves {@code JAVA_HOME} from env, standard OS JDK roots, Homebrew, SDKMAN, or current JVM.
     *
     * @param osFamily       OS family
     * @param env            environment variables
     * @param userHome       user home directory
     * @param currentJvmHome current JVM home
     * @return resolved JDK root or {@code null}
     */
    public static @Nullable Path resolveJavaHome(
            String osFamily, Map<String, String> env, String userHome, String currentJvmHome) {
        String existing = env.get("JAVA_HOME");
        if (existing != null && !existing.isBlank()) {
            Path p = Paths.get(existing.trim());
            if (Files.isDirectory(p)) {
                return p;
            }
        }
        if (!currentJvmHome.isBlank()) {
            Path jvmPath = Paths.get(currentJvmHome.trim());
            if (Files.isDirectory(jvmPath.resolve("bin"))) {
                return jvmPath;
            }
        }
        return scanStandardJavaHomes(osFamily, userHome);
    }

    private static @Nullable Path scanStandardJavaHomes(String osFamily, String userHome) {
        List<Path> candidates = new ArrayList<>();
        if ("macos".equals(osFamily)) {
            addMatchingChildren(Paths.get("/Library/Java/JavaVirtualMachines"), "Contents/Home", candidates);
            candidates.add(Paths.get("/opt/homebrew/opt/openjdk@25/libexec/openjdk.jdk/Contents/Home"));
            candidates.add(Paths.get("/opt/homebrew/opt/openjdk/libexec/openjdk.jdk/Contents/Home"));
        } else if ("linux".equals(osFamily)) {
            addMatchingChildren(Paths.get("/usr/lib/jvm"), "", candidates);
        } else if ("windows".equals(osFamily)) {
            String pf = System.getenv("ProgramFiles");
            if (pf != null && !pf.isBlank()) {
                addMatchingChildren(Paths.get(pf, "Eclipse Adoptium"), "", candidates);
                addMatchingChildren(Paths.get(pf, "Java"), "", candidates);
            }
        }
        if (!userHome.isBlank()) {
            candidates.add(Paths.get(userHome, ".sdkman/candidates/java/current"));
        }
        for (Path c : candidates) {
            if (Files.isDirectory(c.resolve("bin"))) {
                return c;
            }
        }
        return null;
    }

    private static void addMatchingChildren(Path root, String subPath, List<Path> out) {
        if (!Files.isDirectory(root)) {
            return;
        }
        for (Path child : listSubdirsSortedBySemverDesc(root)) {
            out.add(subPath.isEmpty() ? child : child.resolve(subPath));
        }
    }

    /**
     * Lists subdirectories sorted by numeric semver descending (e.g. {@code v22.14.0 > v9.9.0},
     * {@code 19.0 > 9.0}).
     *
     * @param parent parent directory
     * @return sorted directory list
     */
    public static List<Path> listSubdirsSortedBySemverDesc(Path parent) {
        if (!Files.isDirectory(parent)) {
            return List.of();
        }
        try (Stream<Path> s = Files.list(parent)) {
            return s.filter(Files::isDirectory)
                    .sorted(Comparator.comparing(DashboardJson::fileNameOf, HostEnvSupport::compareSemverDesc))
                    .toList();
        } catch (IOException e) {
            return List.of();
        }
    }

    /**
     * Compares two version strings numerically in descending order.
     *
     * @param a first version string
     * @param b second version string
     * @return negative if {@code a} has higher version than {@code b}
     */
    public static int compareSemverDesc(String a, String b) {
        List<Integer> pa = parseVersionParts(a);
        List<Integer> pb = parseVersionParts(b);
        int max = Math.max(pa.size(), pb.size());
        for (int i = 0; i < max; i++) {
            int va = i < pa.size() ? pa.get(i) : 0;
            int vb = i < pb.size() ? pb.get(i) : 0;
            if (va != vb) {
                return Integer.compare(vb, va);
            }
        }
        return b.compareToIgnoreCase(a);
    }

    private static List<Integer> parseVersionParts(String raw) {
        List<Integer> nums = new ArrayList<>();
        Matcher m = VERSION_PART.matcher(raw);
        while (m.find()) {
            try {
                nums.add(Integer.parseInt(m.group()));
            } catch (NumberFormatException ignored) {
                nums.add(Integer.MAX_VALUE);
            }
        }
        return nums;
    }

    private static boolean hasValidDirEnv(Map<String, String> env, String key) {
        String val = env.get(key);
        return val != null && !val.isBlank() && Files.isDirectory(Paths.get(val.trim()));
    }

    private static boolean isBlank(@Nullable String s) {
        return s == null || s.isBlank();
    }

    /**
     * Atomically writes {@code content} to {@code dest} with owner-only POSIX {@code 0600} permissions.
     *
     * @param dest    destination file path
     * @param content UTF-8 file contents
     * @throws IOException if writing or moving fails
     */
    public static void writeOwnerOnly(Path dest, String content) throws IOException {
        Path parent = dest.getParent();
        if (parent == null) {
            throw new IOException("No parent directory for " + dest);
        }
        Files.createDirectories(parent);
        Path tmp = Files.createTempFile(parent, "shaft-", ".tmp");
        try {
            applyOwnerOnlyPermissions(tmp);
            Files.writeString(tmp, content, StandardCharsets.UTF_8);
            applyOwnerOnlyPermissions(tmp);
            try {
                Files.move(tmp, dest, StandardCopyOption.REPLACE_EXISTING, StandardCopyOption.ATOMIC_MOVE);
            } catch (AtomicMoveNotSupportedException ignored) {
                Files.move(tmp, dest, StandardCopyOption.REPLACE_EXISTING);
            }
            applyOwnerOnlyPermissions(dest);
        } finally {
            Files.deleteIfExists(tmp);
        }
    }

    /**
     * Restricts {@code file} to owner read/write ({@code 0600} on POSIX; best-effort on Windows).
     *
     * @param file target file path
     */
    public static void applyOwnerOnlyPermissions(Path file) {
        try {
            if (file.getFileSystem().supportedFileAttributeViews().contains("posix")) {
                Files.setPosixFilePermissions(file, OWNER_READ_WRITE);
                return;
            }
        } catch (IOException | UnsupportedOperationException ignored) {
            // Fall through to File.setReadable/Writable owner-only below.
        }
        var f = file.toFile();
        if (!f.setReadable(false, false) || !f.setReadable(true, true)
                || !f.setWritable(false, false) || !f.setWritable(true, true)) {
            // Best-effort owner-only restriction on non-POSIX filesystems.
        }
    }
}
