package com.shaft.commandline.command;

import com.shaft.commandline.ShaftCli;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;
import picocli.CommandLine;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.json.JsonMapper;

import java.io.PrintWriter;
import java.io.StringWriter;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;

class TriageCommandTest {

    @TempDir
    Path tempDir;

    @Test
    void emptyDirectoryReportsNoDataWithoutStartingMcp() {
        StringWriter out = new StringWriter();
        int exit = new CommandLine(new ShaftCli())
                .setOut(new PrintWriter(out, true))
                .execute("triage", "--dir", tempDir.toString(), "--json");
        Assertions.assertEquals(0, exit);
        JsonNode root = JsonMapper.builder().build().readTree(out.toString());
        Assertions.assertEquals("NO_DATA", root.path("status").asText());
        Assertions.assertEquals(0, root.path("counts").path("total").asInt());
    }

    @Test
    void clustersFailuresHealedLocatorsAndBatchRerunFromExecutionSummaryJson() throws Exception {
        Path reportDir = Files.createDirectories(tempDir.resolve("executionSummaryReport"));
        Files.writeString(reportDir.resolve("execution-summary.json"), """
                {
                  "schemaVersion": "2.0",
                  "summary": { "total": 3, "passed": 1, "failed": 2, "skipped": 0, "healedCount": 1 },
                  "cases": [
                    {
                      "suite": "CheckoutSuite",
                      "className": "com.example.CheckoutTest",
                      "methodName": "payFailOne",
                      "displayName": "payFailOne",
                      "status": "FAILED",
                      "doctorCauseCategory": "LOCATOR_NOT_FOUND",
                      "failureHeadline": "NoSuchElementException: Unable to locate pay-btn"
                    },
                    {
                      "suite": "CheckoutSuite",
                      "className": "com.example.CheckoutTest",
                      "methodName": "payFailTwo",
                      "displayName": "payFailTwo",
                      "status": "FAILED",
                      "doctorCauseCategory": "LOCATOR_NOT_FOUND",
                      "failureHeadline": "NoSuchElementException: Unable to locate pay-btn"
                    }
                  ],
                  "healedLocators": [
                    {
                      "sourceLocation": "PayPage.java:18",
                      "originalLocator": "By.id: old-pay",
                      "healedLocator": "By.cssSelector: [data-testid='pay']",
                      "confidence": 0.96,
                      "javaPatchDiff": "- By.id: old-pay\\n+ By.cssSelector: [data-testid='pay']"
                    }
                  ]
                }
                """, StandardCharsets.UTF_8);

        StringWriter out = new StringWriter();
        int exit = new CommandLine(new ShaftCli())
                .setOut(new PrintWriter(out, true))
                .execute("triage", "--dir", tempDir.toString(), "--json");
        Assertions.assertEquals(1, exit);

        JsonNode root = JsonMapper.builder().build().readTree(out.toString());
        Assertions.assertEquals("FAIL", root.path("status").asText());
        Assertions.assertEquals(3, root.path("counts").path("total").asInt());
        Assertions.assertEquals(1, root.path("clusters").size());
        Assertions.assertEquals("LOCATOR_NOT_FOUND", root.path("clusters").get(0).path("cause").asText());
        Assertions.assertEquals(2, root.path("clusters").get(0).path("impacted").asInt());
        Assertions.assertEquals(1, root.path("healedLocators").size());
        Assertions.assertTrue(root.path("healedLocators").get(0).path("javaPatchDiff").asText().contains("By.cssSelector"));
        Assertions.assertTrue(root.path("batchRerun").asText().contains("com.example.CheckoutTest#payFailOne"));
        Assertions.assertTrue(root.path("batchRerun").asText().contains("com.example.CheckoutTest#payFailTwo"));

        StringWriter humanOut = new StringWriter();
        int humanExit = new CommandLine(new ShaftCli())
                .setOut(new PrintWriter(humanOut, true))
                .execute("triage", "--dir", tempDir.toString());
        Assertions.assertEquals(1, humanExit);
        Assertions.assertTrue(humanOut.toString().contains("+ By.cssSelector: [data-testid='pay']"));
    }

    @Test
    void clustersAllureResultsOfflineWhenExecutionSummaryIsAbsent() throws Exception {
        Path allureDir = Files.createDirectories(tempDir.resolve("allure-results"));
        Files.writeString(allureDir.resolve("a-result.json"), """
                {
                  "uuid": "a1",
                  "historyId": "h1",
                  "name": "com.example.ApiTest.timeoutCheck",
                  "fullName": "com.example.ApiTest.timeoutCheck",
                  "status": "failed",
                  "statusDetails": { "message": "TimeoutException: 504 Gateway Timeout" }
                }
                """, StandardCharsets.UTF_8);

        StringWriter out = new StringWriter();
        int exit = new CommandLine(new ShaftCli())
                .setOut(new PrintWriter(out, true))
                .execute("triage", "--dir", tempDir.toString(), "--json");
        Assertions.assertEquals(1, exit);

        JsonNode root = JsonMapper.builder().build().readTree(out.toString());
        Assertions.assertEquals("FAIL", root.path("status").asText());
        Assertions.assertEquals(1, root.path("clusters").size());
        Assertions.assertEquals("TIMEOUT_NETWORK_5XX", root.path("clusters").get(0).path("cause").asText());
    }

    @Test
    void handlesEmptyTargetAndInvalidMaxClustersGracefully(@TempDir Path emptyDir) {
        StringWriter err = new StringWriter();
        int badExit = new CommandLine(new ShaftCli())
                .setErr(new PrintWriter(err, true))
                .execute("triage", "--dir", emptyDir.toString(), "--max-clusters", "0");
        Assertions.assertEquals(2, badExit);
        Assertions.assertTrue(err.toString().contains("--max-clusters must be positive"));

        StringWriter human = new StringWriter();
        int okExit = new CommandLine(new ShaftCli())
                .setOut(new PrintWriter(human, true))
                .execute("triage", "--dir", emptyDir.toString());
        Assertions.assertEquals(0, okExit);
        Assertions.assertTrue(human.toString().contains("NO_DATA"));
    }

    @Test
    void aggregatesHealReportsWithoutExecutionSummaryAndClassifiesCauses(@TempDir Path dir) throws Exception {
        Path allureDir = Files.createDirectories(dir.resolve("allureResults"));
        Files.writeString(allureDir.resolve("b-result.json"), """
                {"uuid":"b1","historyId":"hb1","name":"com.ex.A.crash","fullName":"com.ex.A.crash","status":"failed","statusDetails":{"message":"NoSuchSessionException: crashed"}}
                """, StandardCharsets.UTF_8);
        Files.writeString(allureDir.resolve("c-result.json"), """
                {"uuid":"c1","historyId":"hc1","name":"com.ex.B.assertFail","fullName":"com.ex.B.assertFail","status":"failed","statusDetails":{"message":"AssertionError: expected x"}}
                """, StandardCharsets.UTF_8);
        Path healReports = Files.createDirectories(dir.resolve("shaft-heal").resolve("reports"));
        Files.writeString(healReports.resolve("heal-1.json"), """
                {"attemptId":"CheckoutPage.java:12","originalLocator":"By.id: a","decision":{"status":"RECOVERED","selectedCandidateId":"c1","confidence":0.89},"candidates":[{"candidateId":"c1","proposedLocator":"By.id: b"}]}
                """, StandardCharsets.UTF_8);

        StringWriter out = new StringWriter();
        int exit = new CommandLine(new ShaftCli())
                .setOut(new PrintWriter(out, true))
                .execute("triage", "--dir", dir.toString(), "--json");
        Assertions.assertEquals(1, exit);
        JsonNode root = JsonMapper.builder().build().readTree(out.toString());
        Assertions.assertEquals(2, root.path("clusters").size());
        Assertions.assertEquals(1, root.path("healedLocators").size());
        Assertions.assertTrue(root.path("healedLocators").get(0).path("javaPatchDiff").asText().contains("By.id: b"));
    }

    @Test
    void gradleBatchRerunAndZeroExitOnPass(@TempDir Path gp) throws Exception {
        Files.writeString(gp.resolve("build.gradle.kts"), "plugins { java }", StandardCharsets.UTF_8);
        Files.writeString(gp.resolve("gradlew"), "#!/bin/sh\n", StandardCharsets.UTF_8);
        Path bd = Files.createDirectories(gp.resolve("build"));
        Files.writeString(bd.resolve("execution-summary.json"),
                "{\"summary\":{\"total\":1,\"failed\":1},\"cases\":[{\"className\":\"a.B\",\"methodName\":\"m\",\"status\":\"FAILED\"}]}",
                StandardCharsets.UTF_8);
        StringWriter out = new StringWriter();
        Assertions.assertEquals(1, new CommandLine(new ShaftCli()).setOut(new PrintWriter(out, true))
                .execute("triage", "--dir", bd.toString(), "--json"));
        boolean win = System.getProperty("os.name", "").toLowerCase(java.util.Locale.ROOT).contains("win");
        String expectedGradle = win ? "gradlew.bat test --tests a.B.m" : "gradlew test --tests a.B.m";
        Assertions.assertTrue(out.toString().contains(expectedGradle), out.toString());
        Files.writeString(bd.resolve("execution-summary.json"),
                "{\"summary\":{\"total\":1,\"passed\":1,\"failed\":0},\"cases\":[]}", StandardCharsets.UTF_8);
        Assertions.assertEquals(0, new CommandLine(new ShaftCli()).setOut(new PrintWriter(new StringWriter(), true))
                .execute("triage", "--dir", bd.toString(), "--json"));
    }
}
