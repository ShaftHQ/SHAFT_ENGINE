package com.shaft.gui.browser;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import org.openqa.selenium.HasDownloads;

import java.io.IOException;
import java.io.UncheckedIOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.PosixFilePermissions;
import java.util.List;
import java.util.stream.Stream;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.doAnswer;
import static org.mockito.Mockito.doThrow;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

class SeleniumBrowserDownloadTest {
    @TempDir
    Path temp;

    private static HasDownloads.DownloadedFile fileNamed(String name) {
        HasDownloads.DownloadedFile file = mock(HasDownloads.DownloadedFile.class);
        when(file.getName()).thenReturn(name);
        when(file.getSize()).thenReturn(5L);
        return file;
    }

    private static long stagingCount(Path dir) throws IOException {
        try (Stream<Path> entries = Files.list(dir)) {
            return entries.filter(p -> p.getFileName().toString().startsWith(".shaft-download-")).count();
        }
    }

    @Test
    void saveAsCopiesDownloadedFileAndRemovesStaging() throws IOException {
        HasDownloads downloads = mock(HasDownloads.class);
        doAnswer(invocation -> {
            Path staging = invocation.getArgument(1);
            Files.writeString(staging.resolve("report.txt"), "hello", StandardCharsets.UTF_8);
            return null;
        }).when(downloads).downloadFile(eq("report.txt"), any(Path.class));

        Path target = temp.resolve("out/report.txt");
        SeleniumBrowserDownload download = new SeleniumBrowserDownload(fileNamed("report.txt"), null, downloads);
        assertSame(download, download.saveAs(target));
        assertEquals("hello", Files.readString(target, StandardCharsets.UTF_8));
        assertEquals(0, stagingCount(target.getParent()));
    }

    @Test
    void saveAsThrowsUncheckedIOExceptionWhenRequestedFileMissing() throws IOException {
        HasDownloads downloads = mock(HasDownloads.class);
        Path target = temp.resolve("missing/report.txt");
        SeleniumBrowserDownload download = new SeleniumBrowserDownload(fileNamed("report.txt"), null, downloads);

        assertThrows(UncheckedIOException.class, () -> download.saveAs(target));
        assertEquals(0, stagingCount(target.getParent()));
    }

    @Test
    void saveAsPreservesRuntimeFailureAndRemovesStaging() throws IOException {
        HasDownloads downloads = mock(HasDownloads.class);
        IllegalStateException boom = new IllegalStateException("download failed");
        doThrow(boom).when(downloads).downloadFile(eq("report.txt"), any(Path.class));

        Path target = temp.resolve("boom/report.txt");
        SeleniumBrowserDownload download = new SeleniumBrowserDownload(fileNamed("report.txt"), null, downloads);

        IllegalStateException thrown = assertThrows(IllegalStateException.class, () -> download.saveAs(target));
        assertSame(boom, thrown);
        assertEquals(0, stagingCount(target.getParent()));
    }

    @Test
    void saveAsPreservesPrimaryFailureWhenCleanupAlsoFails() throws IOException {
        if (System.getProperty("os.name").toLowerCase().contains("win")) {
            return;
        }
        HasDownloads downloads = mock(HasDownloads.class);
        final Path[] capturedStaging = new Path[1];
        doAnswer(invocation -> {
            Path staging = invocation.getArgument(1);
            capturedStaging[0] = staging;
            Path lockedDir = staging.resolve("locked");
            Files.createDirectory(lockedDir);
            Files.writeString(lockedDir.resolve("nested.txt"), "x", StandardCharsets.UTF_8);
            Files.setPosixFilePermissions(lockedDir, PosixFilePermissions.fromString("r-x------"));
            return null;
        }).when(downloads).downloadFile(eq("report.txt"), any(Path.class));

        Path target = temp.resolve("suppressed/report.txt");
        SeleniumBrowserDownload download = new SeleniumBrowserDownload(fileNamed("report.txt"), null, downloads);
        try {
            UncheckedIOException thrown = assertThrows(UncheckedIOException.class, () -> download.saveAs(target));
            assertTrue(thrown.getMessage().contains("Failed to save browser download"), thrown.getMessage());
            assertTrue(List.of(thrown.getSuppressed()).stream()
                    .anyMatch(t -> t instanceof IOException), "cleanup IOException should be suppressed");
        } finally {
            if (capturedStaging[0] != null) {
                Path lockedDir = capturedStaging[0].resolve("locked");
                if (Files.exists(lockedDir)) {
                    Files.setPosixFilePermissions(lockedDir, PosixFilePermissions.fromString("rwx------"));
                    Files.deleteIfExists(lockedDir.resolve("nested.txt"));
                    Files.deleteIfExists(lockedDir);
                }
                Files.deleteIfExists(capturedStaging[0]);
            }
        }
    }

    @Test
    void saveAsThrowsUncheckedIOExceptionWhenCleanupFailsAfterDownloadSucceeded() throws IOException {
        if (System.getProperty("os.name").toLowerCase().contains("win")) {
            return;
        }
        HasDownloads downloads = mock(HasDownloads.class);
        final Path[] capturedStaging = new Path[1];
        doAnswer(invocation -> {
            Path staging = invocation.getArgument(1);
            capturedStaging[0] = staging;
            Files.writeString(staging.resolve("report.txt"), "hello", StandardCharsets.UTF_8);
            Path lockedDir = staging.resolve("locked");
            Files.createDirectory(lockedDir);
            Files.writeString(lockedDir.resolve("nested.txt"), "x", StandardCharsets.UTF_8);
            Files.setPosixFilePermissions(lockedDir, PosixFilePermissions.fromString("r-x------"));
            return null;
        }).when(downloads).downloadFile(eq("report.txt"), any(Path.class));

        Path target = temp.resolve("cleanup-only/report.txt");
        SeleniumBrowserDownload download = new SeleniumBrowserDownload(fileNamed("report.txt"), null, downloads);
        try {
            UncheckedIOException thrown = assertThrows(UncheckedIOException.class, () -> download.saveAs(target));
            assertTrue(thrown.getMessage().contains("Failed to clean temporary download staging"), thrown.getMessage());
            assertEquals("hello", Files.readString(target, StandardCharsets.UTF_8));
        } finally {
            if (capturedStaging[0] != null) {
                Path lockedDir = capturedStaging[0].resolve("locked");
                if (Files.exists(lockedDir)) {
                    Files.setPosixFilePermissions(lockedDir, PosixFilePermissions.fromString("rwx------"));
                    Files.deleteIfExists(lockedDir.resolve("nested.txt"));
                    Files.deleteIfExists(lockedDir);
                }
                Files.deleteIfExists(capturedStaging[0].resolve("report.txt"));
                Files.deleteIfExists(capturedStaging[0]);
            }
        }
    }
}
