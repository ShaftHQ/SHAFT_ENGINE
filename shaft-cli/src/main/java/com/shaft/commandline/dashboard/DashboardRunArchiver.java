package com.shaft.commandline.dashboard;

import org.jspecify.annotations.Nullable;

import java.io.IOException;
import java.nio.file.AtomicMoveNotSupportedException;
import java.nio.file.Files;
import java.nio.file.LinkOption;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.time.LocalDateTime;
import java.time.ZoneId;
import java.time.format.DateTimeFormatter;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.function.Consumer;
import java.util.stream.Stream;

/**
 * Manages collision-safe archival and retention pruning of test run artifacts under
 * {@code target/run-archive/}.
 */
final class DashboardRunArchiver {

    private static final DateTimeFormatter ARCHIVE_TS = DateTimeFormatter.ofPattern("yyyyMMdd-HHmmss-SSS");
    private final Object archiveLock = new Object();

    /** Creates an archive manager for {@code target/run-archive/}. */
    DashboardRunArchiver() {
    }

    /**
     * Archives {@code allure-results/} (or {@code target/allure-results/}) and
     * {@code target/surefire-reports/TEST-*.xml} into a collision-safe folder under
     * {@code target/run-archive/}.
     *
     * @param repoRoot repository root
     * @param scopeTag short scope label for folder naming
     * @param platform target platform label
     * @param logger   optional warning logger
     * @return created archive folder name, or {@code null} when no results exist
     */
    @Nullable String archiveRunResults(
            Path repoRoot, @Nullable String scopeTag, @Nullable String platform, @Nullable Consumer<String> logger) {
        Path allureDir = resolvePopulatedAllureDir(repoRoot);
        Path surefireDir = repoRoot.resolve("target/surefire-reports");
        boolean hasAllure = allureDir != null;
        boolean hasSurefire = hasSurefireXmls(surefireDir);
        if (!hasAllure && !hasSurefire) {
            return null;
        }

        String baseName = buildArchiveFolderPrefix(scopeTag, platform);
        Path targetDir = repoRoot.resolve("target").normalize();
        Path archiveRoot = targetDir.resolve("run-archive").normalize();
        Path staging = null;
        try {
            Files.createDirectories(targetDir);
            Files.createDirectories(archiveRoot);
            staging = Files.createTempDirectory(targetDir, ".archive-stage-");
            if (allureDir != null) {
                copyDirectoryNoSymlinks(allureDir, staging.resolve("allure-results"));
            }
            copySurefireXmls(surefireDir, staging.resolve("surefire-reports"));
            String moved = moveStagingIntoArchive(archiveRoot, staging, baseName);
            staging = null;
            return moved;
        } catch (IOException e) {
            if (logger != null) {
                logger.accept("Archive warning: " + e.getMessage());
            }
            return null;
        } finally {
            if (staging != null && Files.exists(staging)) {
                deleteDirectoryRecursively(staging);
            }
        }
    }

    /**
     * Retains the newest {@code keep} archive directories under {@code <rootDir>/target/run-archive/}
     * and safely deletes older directories without following symlinks.
     *
     * @param rootDir repository root
     * @param keep    number of newest archives to retain ({@code >= 1})
     * @return summary map containing {@code keptCount}, {@code deletedCount}, {@code deletedFolders}, {@code keptFolders}
     * @throws IOException if listing or deleting fails
     */
    Map<String, Object> pruneArchives(Path rootDir, int keep) throws IOException {
        if (keep < 1) {
            throw new IllegalArgumentException("keep must be >= 1");
        }
        Path archiveRoot = rootDir.resolve("target/run-archive").normalize();
        List<String> deleted = new ArrayList<>();
        List<String> kept = new ArrayList<>();

        synchronized (archiveLock) {
            if (Files.isDirectory(archiveRoot)) {
                pruneInsideArchiveRoot(archiveRoot.toRealPath(), keep, kept, deleted);
            }
        }

        Map<String, Object> out = new LinkedHashMap<>();
        out.put("archiveRoot", "target/run-archive");
        out.put("keep", keep);
        out.put("keptCount", kept.size());
        out.put("deletedCount", deleted.size());
        out.put("deletedFolders", deleted);
        out.put("keptFolders", kept);
        return out;
    }

    private void pruneInsideArchiveRoot(
            Path realRoot, int keep, List<String> kept, List<String> deleted) throws IOException {
        List<Path> dirs;
        try (Stream<Path> s = Files.list(realRoot)) {
            dirs = s.filter(p -> Files.isDirectory(p, LinkOption.NOFOLLOW_LINKS)
                            && !Files.isSymbolicLink(p)
                            && !DashboardJson.fileNameOf(p).startsWith("."))
                    .sorted(Comparator.comparing(DashboardJson::fileNameOf).reversed())
                    .toList();
        }
        for (int i = 0; i < dirs.size(); i++) {
            Path dir = dirs.get(i).normalize();
            if (!dir.startsWith(realRoot) || dir.equals(realRoot) || !realRoot.equals(dir.getParent())) {
                continue;
            }
            String name = DashboardJson.fileNameOf(dir);
            if (i < keep) {
                kept.add(name);
            } else {
                deleteDirectoryRecursively(dir);
                deleted.add(name);
            }
        }
    }

    private @Nullable String moveStagingIntoArchive(Path archiveRoot, Path staging, String baseName)
            throws IOException {
        synchronized (archiveLock) {
            String folderName = baseName;
            Path dest = archiveRoot.resolve(folderName).normalize();
            int suffix = 1;
            while (Files.exists(dest)) {
                folderName = baseName + "-" + suffix++;
                dest = archiveRoot.resolve(folderName).normalize();
            }
            if (!dest.startsWith(archiveRoot)) {
                return null;
            }
            try {
                Files.move(staging, dest, StandardCopyOption.ATOMIC_MOVE);
            } catch (AtomicMoveNotSupportedException ignored) {
                Files.move(staging, dest);
            }
            return folderName;
        }
    }

    private static String buildArchiveFolderPrefix(@Nullable String scopeTag, @Nullable String platform) {
        String ts = LocalDateTime.now(ZoneId.systemDefault()).format(ARCHIVE_TS);
        String cleanScope = (scopeTag == null ? "run" : scopeTag).replaceAll("[^A-Za-z0-9_.-]", "");
        if (cleanScope.isEmpty()) {
            cleanScope = "run";
        }
        String cleanPlat = (platform == null || platform.isBlank())
                ? "web"
                : platform.toLowerCase(Locale.ROOT).replaceAll("[^a-z0-9_-]", "");
        if (cleanPlat.isEmpty()) {
            cleanPlat = "web";
        }
        return ts + "-" + cleanScope + "-" + cleanPlat;
    }

    private static @Nullable Path resolvePopulatedAllureDir(Path repoRoot) {
        for (Path candidate : List.of(repoRoot.resolve("allure-results"), repoRoot.resolve("target/allure-results"))) {
            if (Files.isDirectory(candidate) && hasResultJson(candidate)) {
                return candidate;
            }
        }
        return null;
    }

    private static boolean hasResultJson(Path dir) {
        try (Stream<Path> s = Files.list(dir)) {
            return s.anyMatch(p -> DashboardJson.fileNameOf(p).endsWith("-result.json"));
        } catch (IOException e) {
            return false;
        }
    }

    private static boolean hasSurefireXmls(Path surefireDir) {
        if (!Files.isDirectory(surefireDir)) {
            return false;
        }
        try (Stream<Path> s = Files.list(surefireDir)) {
            return s.anyMatch(p -> isSurefireXml(p));
        } catch (IOException e) {
            return false;
        }
    }

    private static boolean isSurefireXml(Path p) {
        if (Files.isSymbolicLink(p) || !Files.isRegularFile(p)) {
            return false;
        }
        String n = DashboardJson.fileNameOf(p);
        return n.startsWith("TEST-") && n.endsWith(".xml");
    }

    private static void copyDirectoryNoSymlinks(Path srcDir, Path destDir) throws IOException {
        try (Stream<Path> walk = Files.walk(srcDir)) {
            for (Path src : walk.toList()) {
                if (Files.isSymbolicLink(src)) {
                    continue;
                }
                Path rel = srcDir.relativize(src);
                Path targetPath = destDir.resolve(rel).normalize();
                if (!targetPath.startsWith(destDir)) {
                    continue;
                }
                if (Files.isDirectory(src)) {
                    Files.createDirectories(targetPath);
                } else if (Files.isRegularFile(src)) {
                    Files.copy(src, targetPath, StandardCopyOption.REPLACE_EXISTING);
                }
            }
        }
    }

    private static void copySurefireXmls(Path surefireDir, Path destDir) throws IOException {
        if (!Files.isDirectory(surefireDir)) {
            return;
        }
        List<Path> xmls;
        try (Stream<Path> s = Files.list(surefireDir)) {
            xmls = s.filter(DashboardRunArchiver::isSurefireXml).toList();
        }
        if (xmls.isEmpty()) {
            return;
        }
        Files.createDirectories(destDir);
        for (Path xml : xmls) {
            Files.copy(xml, destDir.resolve(DashboardJson.fileNameOf(xml)), StandardCopyOption.REPLACE_EXISTING);
        }
    }

    private static void deleteDirectoryRecursively(Path dir) {
        try (Stream<Path> walk = Files.walk(dir)) {
            for (Path p : walk.sorted(Comparator.reverseOrder()).toList()) {
                Files.deleteIfExists(p);
            }
        } catch (IOException ignored) {
            // Best-effort cleanup of staging or pruned directory.
        }
    }
}
