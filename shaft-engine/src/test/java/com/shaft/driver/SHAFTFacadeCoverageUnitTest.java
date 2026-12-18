package com.shaft.driver;

import com.shaft.cli.FileActions;
import com.shaft.cli.SshConnectionOptions;
import com.shaft.cli.TerminalActions;
import com.shaft.driver.DriverFactory;
import com.shaft.driver.internal.DriverFactory.DriverFactoryHelper;
import com.shaft.gui.driver.DriverContract;
import com.shaft.gui.driver.ShaftLocator;
import com.shaft.driver.internal.WizardHelpers;
import com.shaft.gui.internal.natural.NaturalActionExecutor;
import com.shaft.gui.internal.natural.PlaywrightNaturalActionExecutor;
import com.shaft.gui.playwright.internal.PlaywrightSession;
import com.shaft.gui.playwright.internal.PlaywrightSessionFactory;
import org.apache.poi.xssf.usermodel.XSSFWorkbook;
import org.mockito.MockedConstruction;
import org.mockito.MockedStatic;
import org.mockito.Mockito;
import org.testng.Assert;
import org.testng.annotations.Test;

import java.io.ByteArrayInputStream;
import java.io.IOException;
import java.io.UncheckedIOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;

/**
 * Unit coverage for thin {@link SHAFT} facade factories (issue #7077).
 */
public class SHAFTFacadeCoverageUnitTest {

    @Test
    public void locatorFactoriesShouldBuildNativeShaftLocators() {
        ShaftLocator role = SHAFT.GUI.Locator.role("button", "Save");
        ShaftLocator name = SHAFT.GUI.Locator.accessibleName("Email");
        Assert.assertNotNull(role);
        Assert.assertNotNull(name);
        Assert.assertFalse(role.toString().isEmpty());
        Assert.assertFalse(name.toString().isEmpty());
    }


    @Test
    public void apiRequestBuildersShouldBeCreatableWithoutPerforming() {
        SHAFT.API api = new SHAFT.API("https://example.test");
        Assert.assertNotNull(api.get("/v1/items"));
        Assert.assertNotNull(api.post("/v1/items"));
        Assert.assertNotNull(api.put("/v1/items/1"));
        Assert.assertNotNull(api.delete("/v1/items/1"));
        Assert.assertNotNull(api.patch("/v1/items/1"));
        Assert.assertNotNull(SHAFT.API.grpc("localhost:50051"));
    }

    @Test
    public void apiFactoryShouldCreateSession() {
        SHAFT.API api = SHAFT.API.getInstance("https://example.test");
        Assert.assertNotNull(api);
        Assert.assertNotNull(new SHAFT.API("https://example.test"));
    }

    @Test
    public void cliFactoriesShouldReturnActions() {
        TerminalActions terminal = SHAFT.CLI.terminal();
        FileActions files = SHAFT.CLI.file();
        Assert.assertNotNull(terminal);
        Assert.assertNotNull(files);
        SshConnectionOptions options = SshConnectionOptions.builder()
                .host("127.0.0.1")
                .username("coverage")
                .password("secret")
                .build();
        Assert.assertNotNull(SHAFT.CLI.remoteTerminal(options));
        Assert.assertNotNull(SHAFT.CLI.remoteTerminal("127.0.0.1", 22, "coverage", "/tmp", "id_rsa"));
    }

    @Test
    public void validationsFactoriesShouldReturnWizards() {
        WizardHelpers.StandaloneAssertions assertions = SHAFT.Validations.assertThat();
        WizardHelpers.StandaloneVerifications verifications = SHAFT.Validations.verifyThat();
        Assert.assertNotNull(assertions);
        Assert.assertNotNull(verifications);
    }

    @Test
    public void authStateFileShouldRejectBlankAndBuildPath() {
        Assert.expectThrows(NullPointerException.class, () -> SHAFT.Auth.stateFile(null));
        Assert.expectThrows(IllegalArgumentException.class, () -> SHAFT.Auth.stateFile("  "));
        String path = SHAFT.Auth.stateFile("coverageUser");
        Assert.assertTrue(path.endsWith("coverageUser.json"));
    }

    @Test
    public void authSetupShouldReuseExistingCacheFile() throws IOException {
        Path cache = Path.of(SHAFT.Auth.stateFile("coverageCachedUser"));
        Files.createDirectories(cache.getParent());
        Files.writeString(cache, "{\"schemaVersion\":\"1.0\"}");
        try {
            boolean[] ran = {false};
            String returned = SHAFT.Auth.setup("coverageCachedUser", driver -> ran[0] = true);
            Assert.assertEquals(returned, cache.toString());
            Assert.assertFalse(ran[0], "cache hit must not run the login flow");
        } finally {
            Files.deleteIfExists(cache);
        }
    }

    @Test
    public void authSetupShouldInvokeFlowRunnerOnCacheMiss() throws IOException {
        String name = "coverageMissUser-" + System.nanoTime();
        Path cache = Path.of(SHAFT.Auth.stateFile(name));
        Files.deleteIfExists(cache);
        SHAFT.Auth.FlowRunner previous = SHAFT.Auth.flowRunner();
        try {
            boolean[] ran = {false};
            SHAFT.Auth.flowRunner((flow, path) -> {
                ran[0] = true;
                try {
                    Path out = Path.of(path);
                    Files.createDirectories(out.getParent());
                    Files.writeString(out, "{\"ok\":true}");
                } catch (IOException e) {
                    throw new UncheckedIOException(e);
                }
                flow.accept(null);
            });
            String returned = SHAFT.Auth.setup(name, driver -> {
            });
            Assert.assertTrue(ran[0]);
            Assert.assertEquals(returned, cache.toString());
            Assert.assertTrue(Files.exists(cache));
        } finally {
            SHAFT.Auth.flowRunner(previous);
            Files.deleteIfExists(cache);
        }
    }

    @Test
    public void testDataFactoriesShouldLoadTempFiles() throws IOException {
        Path json = Files.createTempFile("shaft-coverage", ".json");
        Path yaml = Files.createTempFile("shaft-coverage", ".yaml");
        Path csv = Files.createTempFile("shaft-coverage", ".csv");
        Path xlsx = Files.createTempFile("shaft-coverage", ".xlsx");
        try {
            Files.writeString(json, "{\"k\":\"v\"}");
            Files.writeString(yaml, "k: v\n");
            Files.writeString(csv, "a,b\n1,2\n");
            try (XSSFWorkbook wb = new XSSFWorkbook()) {
                wb.createSheet("s");
                try (var out = Files.newOutputStream(xlsx)) {
                    wb.write(out);
                }
            }
            Assert.assertNotNull(SHAFT.TestData.JSON.getInstance(json.toString()));
            Assert.assertNotNull(SHAFT.TestData.YAML.getInstance(yaml.toString()));
            Assert.assertNotNull(SHAFT.TestData.CSV.getInstance(csv.toString()));
            Assert.assertNotNull(SHAFT.TestData.EXCEL.getInstance(xlsx.toString()));
            Assert.assertNotNull(new SHAFT.TestData.CSV(csv.toString()));
            Assert.assertNotNull(new SHAFT.TestData.EXCEL(xlsx.toString()));
        } finally {
            Files.deleteIfExists(json);
            Files.deleteIfExists(yaml);
            Files.deleteIfExists(csv);
            Files.deleteIfExists(xlsx);
        }
    }

    @Test
    public void contractsFacadesShouldBeCallableWithoutSession() {
        SHAFT.Contracts.stopRecording();
        SHAFT.Contracts.stopValidation();
    }

    @Test
    public void reportFacadesShouldLogAndAttach() {
        SHAFT.Report.log("coverage discrete log");
        SHAFT.Report.report("coverage report step");
        SHAFT.Report.report("coverage failed step", io.qameta.allure.model.Status.FAILED);
        SHAFT.Report.attach("text/plain", "coverage.txt", "hello");
        SHAFT.Report.attach("text/plain", "coverage-stream.txt",
                new ByteArrayInputStream("stream".getBytes(StandardCharsets.UTF_8)));
    }

    @Test
    public void infrastructureOptionsShouldBuildFromProperties() {
        Assert.assertNotNull(SHAFT.Infrastructure.options());
        Assert.assertNotNull(SHAFT.Infrastructure.catalog());
    }

    @Test
    public void propertiesFacadeShouldExposeConfiguredBuckets() {
        Assert.assertNotNull(SHAFT.Properties.web);
        Assert.assertNotNull(SHAFT.Properties.flags);
        Assert.assertNotNull(SHAFT.Properties.platform);
        Assert.assertNotNull(SHAFT.Properties.reporting);
        Assert.assertNotNull(SHAFT.Properties.timeouts);
        Assert.assertNotNull(SHAFT.Properties.infrastructure);
        Assert.assertNotNull(SHAFT.Properties.api);
        Assert.assertNotNull(SHAFT.Properties.mobile);
        Assert.assertNotNull(SHAFT.Properties.visuals);
        Assert.assertNotNull(SHAFT.Properties.healenium);
        Assert.assertNotNull(SHAFT.Properties.healing);
        Assert.assertNotNull(SHAFT.Properties.browserStack);
        Assert.assertNotNull(SHAFT.Properties.jira);
        Assert.assertNotNull(SHAFT.Properties.tinkey);
        Assert.assertNotNull(SHAFT.Properties.pattern);
        Assert.assertNotNull(SHAFT.Properties.paths);
        Assert.assertNotNull(SHAFT.Properties.playwright);
        Assert.assertNotNull(SHAFT.Properties.ocr);
        Assert.assertNotNull(SHAFT.Properties.allure);
        Assert.assertNotNull(SHAFT.Properties.performance);
        Assert.assertNotNull(SHAFT.Properties.lambdaTest);
        Assert.assertNotNull(SHAFT.Properties.pilot);
        Assert.assertNotNull(SHAFT.Properties.managedLocalAi);
        Assert.assertNotNull(SHAFT.Properties.naturalActions);
        Assert.assertNotNull(SHAFT.Properties.capture);
    }

    @Test
    public void dbFacadeFactoriesShouldConstructWithoutConnecting() {
        SHAFT.DB custom = SHAFT.DB.getInstance("jdbc:coverage:mem:shaft");
        Assert.assertNotNull(custom);
        SHAFT.DB typed = SHAFT.DB.getInstance(
                com.shaft.db.DatabaseActions.DatabaseType.MY_SQL,
                "127.0.0.1", "3306", "coverage", "user", "pass");
        Assert.assertNotNull(typed);
        Assert.assertNotNull(new SHAFT.DB("jdbc:coverage:mem:shaft-direct"));
    }

    @Test
    public void apiAdditionalVerbsAndGraphqlBuildersShouldBeCreatable() {
        SHAFT.API api = new SHAFT.API("https://example.test");
        Assert.assertNotNull(api.head("/v1/items"));
        Assert.assertNotNull(api.options("/v1/items"));
        Assert.assertNotNull(api.sendGraphQlRequest("/graphql", "{ ping }"));
        Assert.assertNotNull(api.sendGraphQlRequest("/graphql", "{ ping }", java.util.Map.of("a", 1)));
        Assert.assertNotNull(api.sendGraphQlRequest("/graphql", "{ ping }", java.util.Map.of("a", 1), "fragment X on Y { z }"));
        Assert.assertNotNull(SHAFT.API.grpc(io.grpc.ManagedChannelBuilder.forTarget("localhost:50051").usePlaintext().build()));
    }

    @Test
    public void apiCookieImportExportShouldAcceptNullBrowserWithoutThrowingClassInit() {
        SHAFT.API api = new SHAFT.API("https://example.test");
        Assert.expectThrows(NullPointerException.class, () -> api.importCookiesFrom(null));
        Assert.expectThrows(NullPointerException.class, () -> api.exportCookiesTo(null));
    }

    @Test
    public void cliAndValidationFacadesShouldBeCreatableWithoutSideEffects() {
        Assert.assertNotNull(SHAFT.CLI.terminal());
        Assert.assertNotNull(SHAFT.CLI.file());
        Assert.assertNotNull(SHAFT.Validations.assertThat());
        Assert.assertNotNull(SHAFT.Validations.verifyThat());
        Assert.assertNotNull(SHAFT.API.getInstance("https://example.test"));
        Assert.assertTrue(SHAFT.Auth.stateFile("coverage-session").contains("coverage-session"));
        Assert.assertNotNull(SHAFT.GUI.Locator.role("button", "Save"));
        Assert.assertNotNull(SHAFT.GUI.Locator.accessibleName("Email"));
    }

    @Test
    public void guiDriversExposeNaturalActAndPlaywrightHandle() {
        org.openqa.selenium.WebDriver rawDriver = Mockito.mock(org.openqa.selenium.WebDriver.class);
        DriverFactoryHelper helper = Mockito.mock(DriverFactoryHelper.class);
        try (MockedConstruction<DriverFactory> ignoredFactory = Mockito.mockConstruction(DriverFactory.class,
                (factory, ctx) -> Mockito.when(factory.getHelper(rawDriver)).thenReturn(helper));
             MockedStatic<NaturalActionExecutor> natural = Mockito.mockStatic(NaturalActionExecutor.class)) {
            SHAFT.GUI.WebDriver webDriver = new SHAFT.GUI.WebDriver(rawDriver);
            DriverContract contract = webDriver;
            Assert.assertSame(webDriver.act("Click save", "arg1"), webDriver);
            Assert.assertSame(contract.act("Check title"), webDriver);
            natural.verify(() -> NaturalActionExecutor.perform(helper, "Click save", "arg1"));
            natural.verify(() -> NaturalActionExecutor.perform(helper, "Check title"));
        }

        com.microsoft.playwright.Playwright playwright = Mockito.mock(com.microsoft.playwright.Playwright.class);
        com.microsoft.playwright.Browser browser = Mockito.mock(com.microsoft.playwright.Browser.class);
        com.microsoft.playwright.BrowserContext context = Mockito.mock(com.microsoft.playwright.BrowserContext.class);
        com.microsoft.playwright.Page page = Mockito.mock(com.microsoft.playwright.Page.class);
        PlaywrightSession session = Mockito.mock(PlaywrightSession.class);
        Mockito.when(session.playwright()).thenReturn(playwright);
        try (MockedStatic<PlaywrightSessionFactory> factory = Mockito.mockStatic(PlaywrightSessionFactory.class);
             MockedStatic<PlaywrightNaturalActionExecutor> pwNatural = Mockito.mockStatic(PlaywrightNaturalActionExecutor.class)) {
            factory.when(() -> PlaywrightSessionFactory.attach(playwright, browser, context, page))
                    .thenReturn(session);
            SHAFT.GUI.Playwright pwDriver = new SHAFT.GUI.Playwright(playwright, browser, context, page);
            Assert.assertSame(pwDriver.getPlaywright(), playwright);
            Assert.assertSame(pwDriver.act("Open settings", "tab"), pwDriver);
            pwNatural.verify(() -> PlaywrightNaturalActionExecutor.perform(session, "Open settings", "tab"));
        }
    }

}
