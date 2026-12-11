package com.shaft.capture.generate;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class CapturePageObjectEmitterTest {

    // assert-justified: Assertions verify generated Page Object file path, contents, and rewritten test class.
    @Test
    void emitWritesStandaloneFluentPageObjectAndWiresTestClass(@TempDir Path tempDir) throws Exception {
        Path testFile = tempDir.resolve("src/test/java/tests/CheckoutFlowTest.java");
        Files.createDirectories(testFile.getParent());
        Files.writeString(testFile, sampleGeneratedTest(), StandardCharsets.UTF_8);

        Path pageFile = CapturePageObjectEmitter.emit(testFile, tempDir, "pages.checkout");

        assertTrue(pageFile.endsWith(Path.of("src/main/java/pages/checkout/CheckoutFlowPage.java")),
                "Unexpected Page Object path: " + pageFile);
        assertTrue(Files.isRegularFile(pageFile));

        String pageCode = Files.readString(pageFile, StandardCharsets.UTF_8);
        assertTrue(pageCode.contains("package pages.checkout;"), pageCode);
        assertTrue(pageCode.contains("public final class CheckoutFlowPage"), pageCode);
        assertTrue(pageCode.contains("public static final By "), pageCode);
        assertTrue(pageCode.contains("private final SHAFT.GUI.WebDriver driver;"), pageCode);
        assertTrue(pageCode.contains("public CheckoutFlowPage verifyCheckoutFlow()"), pageCode);
        assertTrue(pageCode.contains("return this;"), pageCode);

        String testCode = Files.readString(testFile, StandardCharsets.UTF_8);
        assertTrue(testCode.contains("import pages.checkout.CheckoutFlowPage;"), testCode);
        assertTrue(testCode.contains("new CheckoutFlowPage(driver).verifyCheckoutFlow();"), testCode);
        assertFalse(testCode.contains("By.id(\"username\")"), "Inline locators must be moved out of @Test");
        assertEquals("CheckoutFlowPage.java", pageFile.getFileName().toString());
    }

    @Test
    void emitHandlesDefaultsReuseAndInvalidInputs(@TempDir Path tempDir) throws Exception {
        assertThrows(IllegalArgumentException.class, () -> CapturePageObjectEmitter.emit(null, tempDir, ""));
        assertThrows(IllegalArgumentException.class,
                () -> CapturePageObjectEmitter.emit(tempDir.resolve("missing.java"), tempDir, ""));

        Path noClass = tempDir.resolve("NoClass.java");
        Files.writeString(noClass, noClassFixture(), StandardCharsets.UTF_8);
        assertThrows(IllegalStateException.class, () -> CapturePageObjectEmitter.emit(noClass, tempDir, ""));

        Path noTest = tempDir.resolve("NoTest.java");
        Files.writeString(noTest, noTestFixture(), StandardCharsets.UTF_8);
        assertThrows(IllegalStateException.class, () -> CapturePageObjectEmitter.emit(noTest, tempDir, ""));

        Path plainFlow = tempDir.resolve("src/test/java/LoginFlow.java");
        Files.createDirectories(plainFlow.getParent());
        Files.writeString(plainFlow, plainFlowFixture(), StandardCharsets.UTF_8);
        Path emitted = CapturePageObjectEmitter.emit(plainFlow, tempDir, "");
        assertTrue(emitted.endsWith(Path.of("src/main/java/pages/LoginFlowPage.java")));
    }

    private static String noClassFixture() {
        return "// empty\n";
    }

    private static String noTestFixture() {
        return "public class NoTest { void helper() {} }\n";
    }

    private static String plainFlowFixture() {
        return "public class LoginFlow {\n"
                + "    private SHAFT.GUI.WebDriver driver;\n\n"
                + "    @Test\n"
                + "    public void verifyFlow() {\n"
                + "        driver.browser().navigateToURL(\"https://example.test\");\n"
                + "        driver.element().click(By.id(\"go\"));\n"
                + "        driver.element().click(By.id(\"go\"));\n"
                + "    }\n"
                + "}\n";
    }

    private static String sampleGeneratedTest() {
        return "package tests;\n\n"
                + "import com.shaft.driver.SHAFT;\n"
                + "import org.openqa.selenium.By;\n"
                + "import org.testng.annotations.Test;\n\n"
                + "public class CheckoutFlowTest {\n"
                + "    private SHAFT.GUI.WebDriver driver;\n\n"
                + "    @Test\n"
                + "    public void verifyCheckoutFlow() {\n"
                + "        driver.browser().navigateToURL(\"https://example.test/login\");\n"
                + "        driver.element().type(By.id(\"username\"), \"alice\");\n"
                + "        driver.element().click(SHAFT.GUI.Locator.hasTagName(\"button\").containsText(\"Submit\").build());\n"
                + "    }\n"
                + "}\n";
    }
}
