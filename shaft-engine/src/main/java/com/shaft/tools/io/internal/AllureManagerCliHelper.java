package com.shaft.tools.io.internal;

import com.shaft.properties.internal.Properties;
import com.shaft.tools.internal.support.InternalCliBridge;
import com.shaft.tools.io.ReportManager;
import org.apache.commons.lang3.SystemUtils;

import java.io.File;
import java.io.FileInputStream;
import java.io.IOException;
import java.io.InputStream;
import java.io.OutputStream;
import java.net.URL;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.nio.file.StandardCopyOption;
import java.security.DigestInputStream;
import java.security.MessageDigest;
import java.util.regex.Matcher;
import java.util.regex.Pattern;
import java.util.zip.ZipEntry;
import java.util.zip.ZipFile;

/**
 * Package-private helper managing Allure 3 CLI resolution, Maven/npm provisioning,
 * and portable Node.js bootstrap with SHA-256 verification.
 */
final class AllureManagerCliHelper {
    private static final String ALLURE_CLI_CACHE_DIR_DEFAULT = System.getProperty("user.home")
            + File.separator + ".m2" + File.separator + "repository"
            + File.separator + "allure" + File.separator + "allure-cli" + File.separator;
    private static final String ALLURE_CLI_MAVEN_ARTIFACT_ID = "allure-cli";
    private static final String NODEJS_CACHE_DIR = System.getProperty("user.home")
            + File.separator + ".m2" + File.separator + "repository"
            + File.separator + "nodejs" + File.separator;
    private static final Pattern SEMVER_IN_TEXT_PATTERN = Pattern.compile("([0-9]+\\.[0-9]+\\.[0-9]+(?:-[A-Za-z0-9.]+)?)");

    private AllureManagerCliHelper() {
    }

    static String resolveAllureCommandPrefixUncached() {
        String allure3Version = Properties.internal.allure3Version();
        String nodeLtsVersion = Properties.internal.nodeLtsVersion();
        if (!allure3Version.matches("[0-9]+\\.[0-9]+\\.[0-9]+(-[A-Za-z0-9.]+)?")) {
            ReportManager.logDiscrete("Invalid allure3Version value '" + allure3Version
                    + "' — must be a SemVer string (e.g. 3.4.0). Report generation skipped.");
            return "";
        }
        if (!nodeLtsVersion.matches("[0-9]+\\.[0-9]+\\.[0-9]+")) {
            ReportManager.logDiscrete("Invalid nodeLtsVersion value '" + nodeLtsVersion
                    + "' — must be a SemVer string (e.g. 20.19.1). Portable Node.js download skipped.");
        }
        if (!Properties.allure.forceConfiguredCliVersion()) {
            ReportManager.logDiscrete("allure.forceConfiguredCliVersion=false is deprecated after allure-bom 3.0.0 (#5798); "
                    + "user-installed 'allure' on PATH is ignored. Using managed Allure 3 CLI.");
        }
        return resolvePrefixFromProviders(allure3Version);
    }

    private static String resolvePrefixFromProviders(String allure3Version) {
        String provisionedPrefix = resolveProvisionedAllureCommandPrefix(allure3Version);
        if (provisionedPrefix != null) {
            ReportManager.logDiscrete("Allure 3 CLI resolved: using Maven-provisioned binary at "
                    + getProvisionedAllureCliJs(allure3Version) + ".");
            return provisionedPrefix;
        }
        if (isExecutableOnPath("npx")) {
            ReportManager.logDiscrete("Allure 3 CLI resolved: using configured npx allure@" + allure3Version + ".");
            return "npx --yes allure@" + allure3Version;
        }
        ReportManager.logDiscrete("Node.js not found on PATH. Downloading portable Node.js v"
                + Properties.internal.nodeLtsVersion() + " to bootstrap Allure 3 CLI...");
        String downloadedNpxPath = downloadNodeJsPortable();
        if (downloadedNpxPath != null) {
            ReportManager.logDiscrete("Allure 3 CLI resolved: using downloaded Node.js npx.");
            return q(downloadedNpxPath) + " --yes allure@" + allure3Version;
        }
        return "";
    }

    static String allureCliCacheRoot() {
        String override = System.getProperty("allure.cli.cacheRoot");
        if (override != null && !override.isBlank()) {
            return override.endsWith(File.separator) ? override : override + File.separator;
        }
        return ALLURE_CLI_CACHE_DIR_DEFAULT;
    }

    static String getAllureCliHome(String allure3Version) {
        return allureCliCacheRoot() + allure3Version + File.separator;
    }

    static String getProvisionedAllureCliJs(String allure3Version) {
        return getAllureCliHome(allure3Version)
                + "node_modules" + File.separator + "allure" + File.separator + "cli.js";
    }

    static boolean isProvisionedAllureCliPresent(String allure3Version) {
        return new File(getProvisionedAllureCliJs(allure3Version)).isFile();
    }

    static String resolveProvisionedAllureCommandPrefix(String allure3Version) {
        if (!isProvisionedAllureCliPresent(allure3Version)) {
            return null;
        }
        String nodeBinary = resolveNodeBinaryForCli();
        if (nodeBinary == null) {
            ReportManager.logDiscrete("Maven-provisioned Allure CLI is present but no Node.js runtime was found to execute it.");
            return null;
        }
        String nodePart = nodeBinary.contains(File.separator) || nodeBinary.contains(" ")
                ? q(nodeBinary) : nodeBinary;
        return nodePart + " " + q(getProvisionedAllureCliJs(allure3Version));
    }

    private static String resolveNodeBinaryForCli() {
        if (isExecutableOnPath("node")) {
            return "node";
        }
        String portableNode = getNodeBinPath();
        if (new File(portableNode).exists()) {
            return portableNode;
        }
        return downloadNodeJsPortable() != null ? getNodeBinPath() : null;
    }

    static boolean tryProvisionAllureCli(String allure3Version) {
        if (!isValidPinnedAllureVersion(allure3Version)) {
            return false;
        }
        if (isProvisionedAllureCliPresent(allure3Version)) {
            return true;
        }
        if (isAllureCliProvisionSkipped()) {
            return false;
        }
        return tryProvisionAllureCliFromMavenZip(allure3Version) || provisionAllureCliViaNpm(allure3Version);
    }

    private static boolean isValidPinnedAllureVersion(String version) {
        return version != null && version.matches("[0-9]+\\.[0-9]+\\.[0-9]+(-[A-Za-z0-9.]+)?");
    }

    private static boolean isAllureCliProvisionSkipped() {
        if (!Boolean.parseBoolean(System.getProperty("allure.cli.skipProvision", "false"))) {
            return false;
        }
        ReportManager.logDiscrete("Skipping Allure CLI Maven-cache provision (allure.cli.skipProvision=true).");
        return true;
    }

    static String getAllureCliMavenZipPath(String allure3Version) {
        String override = System.getProperty("allure.cli.mavenZip");
        if (override != null && !override.isBlank()) {
            return override;
        }
        return System.getProperty("user.home")
                + File.separator + ".m2" + File.separator + "repository"
                + File.separator + "io" + File.separator + "github" + File.separator + "shafthq"
                + File.separator + ALLURE_CLI_MAVEN_ARTIFACT_ID
                + File.separator + allure3Version
                + File.separator + ALLURE_CLI_MAVEN_ARTIFACT_ID + "-" + allure3Version + ".zip";
    }

    static boolean tryProvisionAllureCliFromMavenZip(String allure3Version) {
        if (!isValidPinnedAllureVersion(allure3Version)) {
            return false;
        }
        if (isProvisionedAllureCliPresent(allure3Version)) {
            return true;
        }
        File zipFile = new File(getAllureCliMavenZipPath(allure3Version));
        if (!zipFile.isFile()) {
            return false;
        }
        String cliHome = getAllureCliHome(allure3Version);
        if (!ensureAllureCliHomeReady(cliHome)) {
            return false;
        }
        ReportManager.logDiscrete("Unpacking Maven Allure CLI zip into runtime cache: "
                + zipFile.getAbsolutePath() + " -> " + cliHome);
        return unpackAllureCliZip(zipFile, new File(cliHome)) && verifyProvisionedAllureCliPresent(allure3Version);
    }

    static boolean unpackAllureCliZip(File zipFile, File destinationDir) {
        Path destPath = destinationDir.toPath().toAbsolutePath().normalize();
        try (ZipFile zip = new ZipFile(zipFile)) {
            var entries = zip.entries();
            while (entries.hasMoreElements()) {
                if (!unpackZipEntry(zip, entries.nextElement(), destPath)) {
                    return false;
                }
            }
            return true;
        } catch (IOException e) {
            ReportManager.logDiscrete("Failed to unpack Allure CLI Maven zip: " + e.getMessage());
            return false;
        }
    }

    static boolean unpackZipEntry(ZipFile zip, ZipEntry entry, Path destPath) throws IOException {
        Path target = destPath.resolve(entry.getName()).normalize();
        if (!target.startsWith(destPath)) {
            ReportManager.logDiscrete("Refusing Allure CLI zip entry outside destination: " + entry.getName());
            return false;
        }
        if (entry.isDirectory()) {
            Files.createDirectories(target);
            return true;
        }
        Path parent = target.getParent();
        if (parent != null) {
            Files.createDirectories(parent);
        }
        try (InputStream in = zip.getInputStream(entry)) {
            Files.copy(in, target, StandardCopyOption.REPLACE_EXISTING);
        }
        return true;
    }

    private static boolean provisionAllureCliViaNpm(String allure3Version) {
        String nodeBinary = resolveNodeBinaryForCli();
        if (nodeBinary == null) {
            ReportManager.logDiscrete("Cannot provision Allure CLI into Maven cache: Node.js is unavailable.");
            return false;
        }
        String cliHome = getAllureCliHome(allure3Version);
        if (!ensureAllureCliHomeReady(cliHome)) {
            return false;
        }
        String npmInvocation = buildNpmInstallInvocation(nodeBinary, cliHome, allure3Version);
        if (npmInvocation == null) {
            ReportManager.logDiscrete("Cannot provision Allure CLI: npm is unavailable.");
            return false;
        }
        ReportManager.logDiscrete("Provisioning pinned Allure 3 CLI allure@" + allure3Version
                + " into Maven cache via npm: " + cliHome);
        InternalCliBridge.terminal().performTerminalCommand(npmInvocation);
        return verifyProvisionedAllureCliPresent(allure3Version);
    }

    private static boolean ensureAllureCliHomeReady(String cliHome) {
        File cliHomeDir = new File(cliHome);
        if (!cliHomeDir.mkdirs() && !cliHomeDir.isDirectory()) {
            ReportManager.logDiscrete("Cannot create Allure CLI cache directory: " + cliHome);
            return false;
        }
        return writeAllureCliPackageJson(cliHome);
    }

    private static boolean writeAllureCliPackageJson(String cliHome) {
        try {
            Path packageJson = Path.of(cliHome, "package.json");
            if (!Files.exists(packageJson)) {
                Files.writeString(packageJson, """
                        {
                          "name": "shaft-allure-cli-runtime",
                          "private": true
                        }
                        """);
            }
            return true;
        } catch (IOException e) {
            ReportManager.logDiscrete("Cannot write Allure CLI package.json: " + e.getMessage());
            return false;
        }
    }

    private static boolean verifyProvisionedAllureCliPresent(String allure3Version) {
        boolean present = isProvisionedAllureCliPresent(allure3Version);
        if (!present) {
            ReportManager.logDiscrete("Allure CLI provision finished but cli.js was not found at "
                    + getProvisionedAllureCliJs(allure3Version));
        }
        return present;
    }

    static String buildNpmInstallInvocation(String nodeBinary, String cliHome, String allure3Version) {
        String installArgs = "--prefix " + q(cliHome)
                + " install --no-package-lock --no-save --ignore-scripts allure@" + allure3Version;
        if (isExecutableOnPath("npm") && "node".equals(nodeBinary)) {
            return "npm " + installArgs;
        }
        String npmCli = getNpmCliJsPath();
        if (npmCli != null && new File(npmCli).isFile()) {
            String nodePart = nodeBinary.contains(File.separator) || nodeBinary.contains(" ")
                    ? q(nodeBinary) : nodeBinary;
            return nodePart + " " + q(npmCli) + " " + installArgs;
        }
        return isExecutableOnPath("npm") ? "npm " + installArgs : null;
    }

    static String getNpmCliJsPath() {
        String base = NODEJS_CACHE_DIR + getNodeJsFolderName() + File.separator;
        if (SystemUtils.IS_OS_WINDOWS) {
            return base + "node_modules" + File.separator + "npm" + File.separator + "bin" + File.separator + "npm-cli.js";
        }
        return base + "lib" + File.separator + "node_modules" + File.separator + "npm"
                + File.separator + "bin" + File.separator + "npm-cli.js";
    }

    static String readSystemAllureVersion() {
        try {
            ProcessBuilder pb = SystemUtils.IS_OS_WINDOWS
                    ? new ProcessBuilder("cmd.exe", "/c", "allure", "--version")
                    : new ProcessBuilder("allure", "--version");
            pb.redirectErrorStream(true);
            Process process = pb.start();
            byte[] outputBytes = process.getInputStream().readAllBytes();
            int exitCode = process.waitFor();
            return parseAllureVersionCommandOutput(new String(outputBytes, StandardCharsets.UTF_8).trim(), exitCode);
        } catch (IOException | InterruptedException e) {
            if (e instanceof InterruptedException) {
                Thread.currentThread().interrupt();
            }
            return null;
        }
    }

    static String parseAllureVersionCommandOutput(String output, int exitCode) {
        String parsedVersion = extractSemVerFromText(output);
        return (parsedVersion == null && exitCode != 0) ? null : parsedVersion;
    }

    static String extractSemVerFromText(String text) {
        if (text == null || text.isBlank()) {
            return null;
        }
        Matcher matcher = SEMVER_IN_TEXT_PATTERN.matcher(text);
        return matcher.find() ? matcher.group(1) : null;
    }

    static boolean isExecutableOnPath(String name) {
        if (Thread.currentThread().isInterrupted()) {
            ReportManager.logDiscrete("PATH-check for '" + name + "' skipped due to interrupt; assuming not found.");
            return false;
        }
        try {
            ProcessBuilder pb = SystemUtils.IS_OS_WINDOWS
                    ? new ProcessBuilder("cmd.exe", "/c", "where", name)
                    : new ProcessBuilder("which", name);
            pb.redirectErrorStream(true);
            int exitCode = pb.start().waitFor();
            if (Thread.currentThread().isInterrupted()) {
                ReportManager.logDiscrete("PATH-check for '" + name + "' was interrupted; assuming not found.");
                return false;
            }
            return exitCode == 0;
        } catch (IOException | InterruptedException e) {
            if (e instanceof InterruptedException) {
                ReportManager.logDiscrete("PATH-check for '" + name + "' was interrupted; assuming not found.");
                Thread.currentThread().interrupt();
            }
            return false;
        }
    }

    static String downloadNodeJsPortable() {
        String npxPath = getNpxBinPath();
        if (new File(npxPath).exists()) {
            return npxPath;
        }
        String downloadUrl = getNodeJsDownloadUrl();
        String archiveName = downloadUrl.substring(downloadUrl.lastIndexOf('/') + 1);
        String archivePath = NODEJS_CACHE_DIR + archiveName;
        if (!new File(NODEJS_CACHE_DIR).mkdirs() && !new File(NODEJS_CACHE_DIR).exists()) {
            ReportManager.logDiscrete("Could not create Node.js cache directory: " + NODEJS_CACHE_DIR);
            return null;
        }
        URL downloaded = InternalCliBridge.files().downloadFile(downloadUrl, archivePath);
        if (downloaded == null) {
            ReportManager.logDiscrete("Could not download portable Node.js from " + downloadUrl);
            return null;
        }
        if (!verifyNodeJsChecksum(archivePath, downloadUrl, archiveName)) {
            ReportManager.logDiscrete("Node.js archive integrity check failed. Deleting corrupt download: " + archivePath);
            deleteCorruptArchiveQuietly(Paths.get(archivePath));
            return null;
        }
        return extractAndVerifyNodeJs(downloaded, archivePath, archiveName, npxPath);
    }

    static void deleteCorruptArchiveQuietly(Path archivePath) {
        try {
            Files.deleteIfExists(archivePath);
        } catch (IOException ignored) {
            // Best-effort cleanup of corrupt archive.
        }
    }

    private static String extractAndVerifyNodeJs(URL downloaded, String archivePath, String archiveName, String npxPath) {
        if (archiveName.endsWith(".zip")) {
            InternalCliBridge.files().unpackArchive(downloaded, NODEJS_CACHE_DIR);
        } else {
            InternalCliBridge.terminal().performTerminalCommand("tar -xzf \"" + archivePath + "\" -C \"" + NODEJS_CACHE_DIR + "\"");
        }
        if (!new File(npxPath).exists()) {
            ReportManager.logDiscrete("Node.js extraction appeared to succeed but npx was not found at: " + npxPath);
            return null;
        }
        if (!SystemUtils.IS_OS_WINDOWS) {
            InternalCliBridge.terminal().performTerminalCommand("chmod +x \"" + getNodeBinPath() + "\"");
            InternalCliBridge.terminal().performTerminalCommand("chmod +x \"" + npxPath + "\"");
        }
        return npxPath;
    }

    static boolean verifyNodeJsChecksum(String archivePath, String downloadUrl, String archiveName) {
        String checksumUrl = downloadUrl.substring(0, downloadUrl.lastIndexOf('/') + 1) + "SHASUMS256.txt";
        String checksumFilePath = NODEJS_CACHE_DIR + "SHASUMS256.txt";
        if (InternalCliBridge.files().downloadFile(checksumUrl, checksumFilePath) == null) {
            ReportManager.logDiscrete("Could not download Node.js SHASUMS256.txt from " + checksumUrl
                    + ". Skipping integrity check.");
            return true;
        }
        try {
            String expectedHash = readExpectedSha256(checksumFilePath, archiveName);
            if (expectedHash == null) {
                ReportManager.logDiscrete("Node.js checksum entry not found for '" + archiveName
                        + "' in SHASUMS256.txt. Skipping integrity check.");
                return true;
            }
            String actualHash = computeSha256Hex(archivePath);
            if (!expectedHash.equalsIgnoreCase(actualHash)) {
                ReportManager.logDiscrete("Node.js integrity check failed for '" + archiveName
                        + "'. Expected SHA-256: " + expectedHash + ", computed: " + actualHash);
                return false;
            }
            return true;
        } catch (Exception e) {
            ReportManager.logDiscrete("Could not verify Node.js archive integrity: " + e.getMessage() + ". Skipping check.");
            return true;
        }
    }

    private static String readExpectedSha256(String checksumFilePath, String archiveName) throws IOException {
        for (String rawLine : Files.readAllLines(Paths.get(checksumFilePath))) {
            String line = rawLine.trim();
            if (line.endsWith("  " + archiveName) || line.endsWith("\t" + archiveName)) {
                return line.split("\\s+")[0];
            }
        }
        return null;
    }

    private static String computeSha256Hex(String archivePath) throws Exception {
        MessageDigest md = MessageDigest.getInstance("SHA-256");
        try (InputStream is = new FileInputStream(archivePath);
             DigestInputStream dis = new DigestInputStream(is, md)) {
            dis.transferTo(OutputStream.nullOutputStream());
        }
        StringBuilder sb = new StringBuilder(64);
        for (byte b : md.digest()) {
            sb.append(String.format("%02x", b));
        }
        return sb.toString();
    }

    static String getNodeJsDownloadUrl() {
        String arch = System.getProperty("os.arch", "amd64").toLowerCase();
        boolean isArm = arch.contains("aarch64") || arch.contains("arm");
        String version = Properties.internal.nodeLtsVersion();
        if (SystemUtils.IS_OS_WINDOWS) {
            return "https://nodejs.org/dist/v" + version + "/node-v" + version + "-" + (isArm ? "win-arm64" : "win-x64") + ".zip";
        }
        String osSuffix = SystemUtils.IS_OS_MAC ? "darwin" : "linux";
        return "https://nodejs.org/dist/v" + version + "/node-v" + version + "-" + osSuffix + "-" + (isArm ? "arm64" : "x64") + ".tar.gz";
    }

    static String getNodeJsFolderName() {
        String arch = System.getProperty("os.arch", "amd64").toLowerCase();
        boolean isArm = arch.contains("aarch64") || arch.contains("arm");
        String osSuffix = SystemUtils.IS_OS_WINDOWS ? "win" : (SystemUtils.IS_OS_MAC ? "darwin" : "linux");
        return "node-v" + Properties.internal.nodeLtsVersion() + "-" + osSuffix + "-" + (isArm ? "arm64" : "x64");
    }

    static String getNodeBinPath() {
        String base = NODEJS_CACHE_DIR + getNodeJsFolderName() + File.separator;
        return SystemUtils.IS_OS_WINDOWS ? base + "node.exe" : base + "bin" + File.separator + "node";
    }

    static String getNpxBinPath() {
        String base = NODEJS_CACHE_DIR + getNodeJsFolderName() + File.separator;
        return SystemUtils.IS_OS_WINDOWS ? base + "npx.cmd" : base + "bin" + File.separator + "npx";
    }

    static String q(String path) {
        return "\"" + path + "\"";
    }
}
