package com.shaft.heal.internal;

import tools.jackson.core.JacksonException;
import tools.jackson.databind.ObjectMapper;
import com.shaft.heal.HealingConfiguration;
import com.shaft.heal.ShaftHeal;
import com.shaft.heal.model.HealingReport;
import com.shaft.tools.io.ReportManager;
import io.qameta.allure.Allure;
import io.qameta.allure.AttachmentOptions;

import java.io.ByteArrayInputStream;
import java.io.IOException;
import java.nio.ByteBuffer;
import java.nio.channels.FileChannel;
import java.nio.charset.StandardCharsets;
import java.nio.file.AtomicMoveNotSupportedException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.nio.file.StandardOpenOption;
import java.util.Optional;

final class HealingReportWriter {
    private static final ObjectMapper JSON = new ObjectMapper();
    private final HealingConfiguration configuration;

    HealingReportWriter(HealingConfiguration configuration) {
        this.configuration = configuration;
    }

    void publish(HealingReport report) {
        ShaftHeal.record(report);
        String content;
        try {
            content = JSON.writerWithDefaultPrettyPrinter().writeValueAsString(report) + "\n";
        } catch (JacksonException exception) {
            ReportManager.logDiscrete("SHAFT Heal report serialization failed.");
            return;
        }
        Allure.getLifecycle().addAttachment(
                "SHAFT Heal " + report.attemptId(),
                "application/json",
                new ByteArrayInputStream(content.getBytes(StandardCharsets.UTF_8)),
                AttachmentOptions.withFileExtension(".json"));
        writeLocal(report.attemptId(), content);
        ReportManager.logDiscrete("SHAFT Heal decision: " + report.decision().status()
                + " for " + report.originalLocator() + ".");
    }

    private void writeLocal(String attemptId, String content) {
        Path parent = configuration.historyPath().getParent();
        if (parent != null) {
            writeReportFile(parent.resolve("reports").resolve(attemptId + ".json"), content);
        }
        Optional<Path> durableReports = configuration.durableReportsDirectory();
        durableReports.ifPresent(dir -> writeReportFile(dir.resolve(attemptId + ".json"), content));
    }

    private static void writeReportFile(Path target, String content) {
        Path absolute = target.toAbsolutePath().normalize();
        Path dir = absolute.getParent();
        if (dir == null) {
            return;
        }
        Path temporary = null;
        try {
            Files.createDirectories(dir);
            temporary = Files.createTempFile(dir, ".shaft-heal-report-", ".tmp");
            byte[] bytes = content.getBytes(StandardCharsets.UTF_8);
            try (FileChannel channel = FileChannel.open(
                    temporary, StandardOpenOption.WRITE, StandardOpenOption.TRUNCATE_EXISTING)) {
                ByteBuffer buffer = ByteBuffer.wrap(bytes);
                while (buffer.hasRemaining()) {
                    channel.write(buffer);
                }
                channel.force(true);
            }
            try {
                Files.move(temporary, absolute, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING);
            } catch (AtomicMoveNotSupportedException ignored) {
                Files.move(temporary, absolute, StandardCopyOption.REPLACE_EXISTING);
            }
            temporary = null;
        } catch (IOException ignored) {
            // Allure remains the primary report path.
        } finally {
            if (temporary != null) {
                try {
                    Files.deleteIfExists(temporary);
                } catch (IOException ignored) {
                    // Best-effort cleanup.
                }
            }
        }
    }
}
