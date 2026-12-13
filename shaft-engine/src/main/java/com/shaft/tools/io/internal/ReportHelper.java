package com.shaft.tools.io.internal;

import com.shaft.properties.internal.Properties;
import com.shaft.tools.internal.support.InternalCliBridge;
import com.shaft.tools.io.ReportManager;

import java.io.File;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.ZonedDateTime;
import java.time.format.DateTimeFormatter;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;

/**
 * Provides report-level helper operations for attaching execution artifacts.
 */
public class ReportHelper {
    private static final DateTimeFormatter TIMESTAMP_FORMATTER = DateTimeFormatter.ofPattern("yyyyMMdd-HHmmss");

    /**
     * Attaches the engine log file to the report.
     */
    public static void attachEngineLog() {
        String executionEndTimestamp = TIMESTAMP_FORMATTER.format(ZonedDateTime.now());
        ReportManagerHelper.attachEngineLog(executionEndTimestamp);
    }

    /**
     * Attaches the issues log file to the report.
     */
    public static void attachIssuesLog() {
        String executionEndTimestamp = TIMESTAMP_FORMATTER.format(ZonedDateTime.now());
        ReportManagerHelper.attachIssuesLog(executionEndTimestamp);
    }

    /**
     * Enables logging output temporarily.
     */
    public static void enableLogging() {
        Properties.reporting.set().disableLogging(false);
    }

    /**
     * Disables logging output temporarily.
     */
    public static void disableLogging() {
        Properties.reporting.set().disableLogging(true);
    }

    /**
     * Attaches loaded property files as nested report steps.
     */
    public static void attachPropertyFiles() {
        ReportManager.logDiscrete("Attaching SHAFT property files.");
        disableLogging();
        try {
            String propertiesPath = Properties.paths.properties();
            if (InternalCliBridge.files().doesFileExist(propertiesPath)) {
                List<List<Object>> attachments = new ArrayList<>();
                Arrays.stream(InternalCliBridge.files().listFilesInDirectory(propertiesPath, false).split(System.lineSeparator()))
                        .map(String::trim)
                        .filter(file -> !file.isBlank())
                        .filter(file -> !"default".equals(file))
                        .filter(file -> file.endsWith(".properties"))
                        .filter(file -> Files.isRegularFile(Path.of(propertiesPath, file)))
                        // #7173: secret files are never attached; other files are attached with credentials masked.
                        .filter(file -> !ReportSecrets.isSecretFile(file))
                        .forEach(file -> attachments.add(Arrays.asList("Properties", file.replace(".properties", ""),
                                ReportSecrets.redactProperties(
                                        InternalCliBridge.files().readFile(propertiesPath + File.separator + file)))));
                if (!attachments.isEmpty()) {
                    ReportManagerHelper.logNestedSteps("Property Files", attachments);
                }
            }
        } finally {
            enableLogging();
        }
    }

    /**
     * Attaches the generated Cucumber HTML report when available.
     */
    public static void attachCucumberReport() {
        if (InternalCliBridge.files().doesFileExist("allure-results/cucumberReport.html")) {
            ReportManagerHelper.attach("HTML", "Cucumber Execution Report", InternalCliBridge.files().readFile("allure-results/cucumberReport.html"));
        }
    }
}
