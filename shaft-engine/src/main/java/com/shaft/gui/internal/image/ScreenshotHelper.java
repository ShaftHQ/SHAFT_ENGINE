package com.shaft.gui.internal.image;
import com.shaft.tools.io.internal.RuntimeGuiBridge;
import com.shaft.enums.internal.Screenshots;
import com.shaft.properties.internal.Properties;
import com.shaft.properties.internal.PropertiesHelper;
import com.shaft.tools.io.ReportManager;
import com.shaft.tools.io.internal.FailureReporter;
import com.shaft.tools.io.internal.ReportManagerHelper;
import org.apache.commons.io.output.ByteArrayOutputStream;
import org.apache.logging.log4j.Level;
import org.openqa.selenium.*;
import org.openqa.selenium.chromium.HasCdp;
import org.openqa.selenium.firefox.FirefoxDriver;
import io.appium.java_client.flutter.FlutterIntegrationTestDriver;

import javax.imageio.ImageIO;
import java.awt.*;
import java.awt.image.BufferedImage;
import java.io.ByteArrayInputStream;
import java.io.IOException;
import java.net.URI;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.HashMap;
import java.util.Map;
import java.util.function.Consumer;

public class ScreenshotHelper {
    private static final String JS_RETRIEVE_DEVICE_PIXEL_RATIO = "var pr = window.devicePixelRatio; if (pr != undefined && pr != null)return pr; else return 1.0;";
    private static String AI_AIDED_ELEMENT_IDENTIFICATION_FOLDER_PATH = "";
    private static volatile BufferedImage shaftLogo = null;

    private ScreenshotHelper() {
        throw new IllegalStateException("Utility class");
    }

    public static String getAiAidedElementIdentificationFolderPath() {
        if (AI_AIDED_ELEMENT_IDENTIFICATION_FOLDER_PATH.isEmpty()) {
            // fixes https://github.com/ShaftHQ/SHAFT_ENGINE/issues/808 by respecting OS/Platform information for mobile native
            if (!com.shaft.properties.internal.Properties.isInitialized())
                PropertiesHelper.initialize();
            AI_AIDED_ELEMENT_IDENTIFICATION_FOLDER_PATH = Properties.paths.dynamicObjectRepository()
                    + Properties.platform.targetPlatform() + "/";
            if (RuntimeGuiBridge.isMobileNativeExecution()) {
                if (!Properties.mobile.platformVersion().isEmpty()) {
                    AI_AIDED_ELEMENT_IDENTIFICATION_FOLDER_PATH += Properties.mobile.platformVersion() + "/";
                }
            } else {
                //mobile web, or desktop web
                AI_AIDED_ELEMENT_IDENTIFICATION_FOLDER_PATH += Properties.web.targetBrowserName() + "/";
            }
            return AI_AIDED_ELEMENT_IDENTIFICATION_FOLDER_PATH.replace(".", "_").replace(" ", "_");
        } else {
            return AI_AIDED_ELEMENT_IDENTIFICATION_FOLDER_PATH;
        }
    }

    /**
     * Resolves an existing baseline PNG inside {@code primaryFolderPath}, falling back to its root
     * {@code <OS>/} parent folder when {@code primaryFolderPath} includes a version/browser subfolder
     * and only the root-OS baseline exists (#8380).
     *
     * @param primaryFolderPath primary folder resolved by {@link #getAiAidedElementIdentificationFolderPath()}
     * @param fileName          baseline image file name (including extension)
     * @return the resolved readable path if an existing baseline was found, or {@code primaryFolderPath + fileName}
     */
    public static String resolveBaselineReadPath(String primaryFolderPath, String fileName) {
        String normalizedPrimary = primaryFolderPath.endsWith("/") ? primaryFolderPath : primaryFolderPath + "/";
        if (Files.isRegularFile(Path.of(normalizedPrimary, fileName))) {
            return normalizedPrimary + fileName;
        }
        Path primaryDir = Path.of(normalizedPrimary).normalize();
        Path parent = primaryDir.getParent();
        Path parentName = parent == null ? null : parent.getFileName();
        if (parent != null && parentName != null
                && !"dynamicObjectRepository".equals(parentName.toString())) {
            Path rootOsCandidate = parent.resolve(fileName);
            if (Files.isRegularFile(rootOsCandidate)) {
                String fallback = parent.toString().replace('\\', '/') + "/" + fileName;
                ReportManager.logDiscrete("No versioned visual baseline found at \"" + normalizedPrimary + fileName
                        + "\"; falling back to root-OS baseline \"" + fallback + "\".");
                return fallback;
            }
        }
        return normalizedPrimary + fileName;
    }

    public static BufferedImage overlayShaftEngineLogo(BufferedImage screenshot) {
        if (Boolean.TRUE.equals(Properties.visuals.screenshotParamsWatermark())) {
            try {
                // create graphics object
                Graphics2D screenshotGraphics = screenshot.createGraphics();
                screenshotGraphics.setRenderingHint(RenderingHints.KEY_ANTIALIASING, RenderingHints.VALUE_ANTIALIAS_ON);

                screenshotGraphics.setComposite(
                        AlphaComposite.getInstance(AlphaComposite.SRC_OVER, Properties.visuals.screenshotParamsWatermarkOpacity()));

                // Double-checked locking for thread-safe lazy initialization
                BufferedImage logo = shaftLogo;
                if (logo == null) {
                    synchronized (ScreenshotHelper.class) {
                        logo = shaftLogo;
                        if (logo == null) {
                            // read from custom location
                            String watermarkImagePath = Properties.internal.watermarkImagePath();
                            logo = ImageIO.read(URI.create(watermarkImagePath).toURL());
                            logo = toBufferedImage(
                                    logo.getScaledInstance(screenshot.getWidth() / 8, -1, Image.SCALE_SMOOTH));
                            shaftLogo = logo;
                        }
                    }
                }

                screenshotGraphics.drawImage(logo, screenshot.getWidth() - logo.getWidth(),
                        screenshot.getHeight() - logo.getHeight(), null);
                screenshotGraphics.dispose();
            } catch (IOException e) {
                // do nothing and proceed to return the original screenshot
            }
        }
        return screenshot;
    }

    protected static BufferedImage toBufferedImage(Image img) {
        if (img instanceof BufferedImage) {
            return (BufferedImage) img;
        }

        // Image#getScaledInstance() can round a dimension down to 0 for extreme downscale ratios
        // (e.g. watermarking a very small screenshot); clamp to 1px so this never throws
        // "Width/height cannot be <= 0" instead of just producing a barely-visible watermark.
        int width = Math.max(1, img.getWidth(null));
        int height = Math.max(1, img.getHeight(null));

        // Create a buffered image with transparency
        BufferedImage bufferedImage = new BufferedImage(width, height, BufferedImage.TYPE_INT_ARGB);

        // Draw the image on to the buffered image
        Graphics2D bGr = bufferedImage.createGraphics();
        bGr.drawImage(img, 0, 0, null);
        bGr.dispose();

        // Return the buffered image
        return bufferedImage;
    }

    public static byte[] makeFullScreenshot(WebDriver driver, WebElement... skipElements) throws IOException {
        if (RuntimeGuiBridge.isMobileNativeExecution()) {
            ReportManagerHelper.logDiscrete("Full page screenshots are not supported for mobile native applications. Taking viewport screenshot.", Level.WARN);
            return takeViewportScreenshot(driver, 6);
        }
        if (driver instanceof FirefoxDriver firefoxDriver) {
            return SecretScreenMask.masked(driver, () -> firefoxDriver.getFullPageScreenshotAs(OutputType.BYTES));
        } else if (driver instanceof HasCdp cdpDriver) {
            try {
                return SecretScreenMask.masked(driver, () -> {
                    try {
                        return takeFullPageScreenshotUsingCDP(driver, cdpDriver);
                    } catch (IOException e) {
                        throw new java.io.UncheckedIOException(e);
                    }
                });
            } catch (java.io.UncheckedIOException e) {
                throw e.getCause();
            }
        } else {
            return takeFullPageScreenshotManually(driver, skipElements);
        }
    }

    protected static byte[] takeViewportScreenshot(WebDriver driver, int retryAttempts) {
        return SecretScreenMask.masked(driver, () -> captureViewport(driver, retryAttempts));
    }

    private static byte[] captureViewport(WebDriver driver, int retryAttempts) {
        if (driver instanceof FlutterIntegrationTestDriver flutterDriver) {
            return takeFlutterIntegrationScreenshot(flutterDriver);
        }
        try {
            return ((TakesScreenshot) driver).getScreenshotAs(OutputType.BYTES);
        } catch (RuntimeException exception) {
            if (retryAttempts <= 0) {
                ReportManagerHelper.logDiscrete(exception, Level.WARN);
                ReportManagerHelper.logDiscrete("Could not take a screenshot after 5 attempts.", Level.WARN);
                return null;
            } else if (isHungDriverScreenshotFailure(exception) || isDeadSessionScreenshotFailure(exception)) {
                // Hung mid-navigation sessions (Safari after a never-completing load) time out
                // the WebDriver HTTP client. Soft-degrade so action reporting can still write
                // its Allure step instead of being replaced by a screenshot failure (#5528).
                ReportManagerHelper.logDiscrete(exception, Level.WARN);
                ReportManagerHelper.logDiscrete("Could not take a screenshot; continuing without evidence.", Level.WARN);
                return null;
            } else
                // java.lang.RuntimeException: Unexpected result for screenshot command: com.google.common.collect.Maps$TransformedEntriesMap instance
                if (exception.getMessage() != null && (exception.getMessage().contains("Permission denied to access property \"pageXOffset\" on cross-origin object")
                        || exception.getMessage().contains("not connected to DevTools")
                        || exception.getMessage().contains("unhandled inspector error: {\"code\":-32000,\"message\":\"Unable to capture screenshot\"}"))) {
                    // Ubuntu_Firefox_Grid
                    // org.openqa.selenium.WebDriverException: SecurityError: Permission denied to access property "pageXOffset" on cross-origin object
                    // MacOSX_Chrome_Local
                    // org.openqa.selenium.WebDriverException: disconnected: not connected to DevTools
                    // Ubuntu_Edge_Grid, Ubuntu_Chrome_Grid
                    // org.openqa.selenium.WebDriverException: unknown error: unhandled inspector error: {"code":-32000,"message":"Unable to capture screenshot"}
                    driver.switchTo().defaultContent();
                    return captureViewport(driver, retryAttempts - 1);
                } else {
                    FailureReporter.fail(ScreenshotHelper.class, "Failed to capture a screenshot", exception);
                    return null;
                }
        }
    }

    private static byte[] takeFlutterIntegrationScreenshot(JavascriptExecutor driver) {
        try {
            Object result = driver.executeScript("flutter: screenshot");
            if (result instanceof byte[] bytes && bytes.length > 0) {
                return bytes;
            }
            if (result instanceof String encoded && !encoded.isBlank()) {
                return OutputType.BYTES.convertFromBase64Png(encoded);
            }
        } catch (RuntimeException ignored) {
            ReportManagerHelper.logDiscrete("Flutter screenshot helper failed; falling back to W3C capture.", Level.WARN);
        }
        if (!(driver instanceof TakesScreenshot screenshotDriver)) {
            return null;
        }
        try {
            return screenshotDriver.getScreenshotAs(OutputType.BYTES);
        } catch (RuntimeException exception) {
            if (isDeadSessionScreenshotFailure(exception) || isHungDriverScreenshotFailure(exception)) {
                ReportManagerHelper.logDiscrete(exception, Level.WARN);
                ReportManagerHelper.logDiscrete("Could not take a screenshot; continuing without evidence.", Level.WARN);
                return null;
            }
            FailureReporter.fail(ScreenshotHelper.class, "Failed to capture a screenshot", exception);
            return null;
        }
    }

    private static boolean isDeadSessionScreenshotFailure(Throwable exception) {
        for (Throwable cursor = exception; cursor != null; cursor = cursor.getCause()) {
            if (cursor instanceof NoSuchSessionException) {
                return true;
            }
            String message = cursor.getMessage();
            if (message != null) {
                String lowered = message.toLowerCase(java.util.Locale.ROOT);
                if (lowered.contains("no such session")
                        || lowered.contains("session is either terminated")
                        || lowered.contains("unexpectedly shut down")) {
                    return true;
                }
            }
        }
        return false;
    }

    private static boolean isHungDriverScreenshotFailure(Throwable exception) {
        for (Throwable cursor = exception; cursor != null; cursor = cursor.getCause()) {
            if (cursor instanceof TimeoutException
                    || cursor instanceof java.util.concurrent.TimeoutException
                    || cursor instanceof java.net.http.HttpTimeoutException) {
                return true;
            }
            String message = cursor.getMessage();
            if (message != null && message.toLowerCase(java.util.Locale.ROOT).contains("request timed out")) {
                return true;
            }
        }
        return false;
    }

    @SuppressWarnings("unchecked")
    private static byte[] takeFullPageScreenshotUsingCDP(WebDriver driver, HasCdp cdpDriver) throws IOException {
        try {
            Map<String, Object> screenshot_config = new HashMap<>();
            screenshot_config.put("optimizeForSpeed", true);
            screenshot_config.put("captureBeyondViewport", true);
            screenshot_config.put("fromSurface", true);
            var result = cdpDriver.executeCdpCommand("Page.captureScreenshot", screenshot_config);
            String base64EncodedPng = (String) ((Map<String, ?>) result).get("data");
            return OutputType.BYTES.convertFromBase64Png(base64EncodedPng);
        } catch (org.openqa.selenium.TimeoutException | UnsupportedCommandException exception) {
                /* Error:  org.openqa.selenium.TimeoutException: java.net.http.HttpTimeoutException: request timed out
                    Build info: version: '4.16.1', revision: '9b4c83354e'
                    System info: os.name: 'Mac OS X', os.arch: 'x86_64', os.version: '12.7.1', java.version: '21.0.1'
                    Driver info: org.openqa.selenium.chrome.ChromeDriver
                    Command: [xxx, executeCdpCommand {cmd=Page.captureScreenshot, params={fromSurface=true, optimizeForSpeed=true, captureBeyondViewport=true, clip={width=1905, x=0, y=0, scale=1, height=2555}}}]
                 */
            // in some cases it was noticed that the full page screenshot Cdp command can cause a timeout, and therefore a workaround should be implemented

            // Issue #3794: on a remote MicrosoftEdge grid session, Selenium's AdditionalHttpCommands
            // ServiceLoader merge has no per-browser isApplicable() concept -- both selenium-chrome-driver
            // and selenium-edge-driver register "executeCdpCommand" with different URL templates, and
            // chrome's (/goog/cdp/execute) wins even for an Edge session, so the Edge node 404s it:
            // org.openqa.selenium.UnsupportedCommandException: unknown command: unknown command: session/xxx/goog/cdp/execute
            // (this catch was present for #2841 but was accidentally dropped by the #2895 refactor)
            return takeFullPageScreenshotManually(driver);
        }
    }

    private static byte[] takeFullPageScreenshotManually(WebDriver driver, WebElement... skipElements) throws IOException {
        // Plain mocks / non-JS drivers cannot stitch a full page; fall back to the viewport shot
        // instead of ClassCastException (MacOSX_Chrome_Local nightly fingerprint #6133).
        if (!(driver instanceof JavascriptExecutor)) {
            return new ScreenshotManager().takeScreenshot(driver, null, Screenshots.VIEWPORT);
        }
        // scroll up first to start taking screenshots
        scrollVerticallyTo(driver, 0);
        hideScroll(driver);
        // No need to hide elements for first attempt
        byte[] bytes = new ScreenshotManager().takeScreenshot(driver, null, Screenshots.VIEWPORT);

        showHideElements(driver, true, skipElements);
        long longScrollHeight = (Long) ((JavascriptExecutor) driver)
                .executeScript("return Math.max(" + "document.body.scrollHeight, document.documentElement.scrollHeight,"
                        + "document.body.offsetHeight, document.documentElement.offsetHeight,"
                        + "document.body.clientHeight, document.documentElement.clientHeight);");

        BufferedImage image = ImageIO.read(new ByteArrayInputStream(bytes));
        int capturedWidth = image.getWidth();
        int capturedHeight = image.getHeight();

        double devicePixelRatio = ((Number) ((JavascriptExecutor) driver).executeScript(JS_RETRIEVE_DEVICE_PIXEL_RATIO))
                .doubleValue();

        int scrollHeight = (int) longScrollHeight;

        int adaptedCapturedHeight = (int) (((double) capturedHeight) / devicePixelRatio);

        BufferedImage resultingImage;

        if (Math.abs(adaptedCapturedHeight - scrollHeight) > 40) {
            int times = scrollHeight / adaptedCapturedHeight;
            int leftover = scrollHeight % adaptedCapturedHeight;

            final BufferedImage tiledImage = new BufferedImage(capturedWidth,
                    (int) (((double) scrollHeight) * devicePixelRatio), BufferedImage.TYPE_INT_RGB);
            Graphics2D g2dTile = tiledImage.createGraphics();
            g2dTile.drawImage(image, 0, 0, null);

            int scroll = 0;
            for (int i = 0; i < times - 1; i++) {
                scroll += adaptedCapturedHeight;
                scrollVerticallyTo(driver, scroll);
                BufferedImage nextImage = ImageIO.read(new ByteArrayInputStream(new ScreenshotManager().takeScreenshot(driver, null, Screenshots.VIEWPORT)));
                g2dTile.drawImage(nextImage, 0, (i + 1) * capturedHeight, null);
            }
            if (leftover > 0) {
                scroll += adaptedCapturedHeight;
                scrollVerticallyTo(driver, scroll);
                BufferedImage nextImage = ImageIO.read(new ByteArrayInputStream(new ScreenshotManager().takeScreenshot(driver, null, Screenshots.VIEWPORT)));
                BufferedImage lastPart = nextImage.getSubimage(0,
                        nextImage.getHeight() - (int) (((double) leftover) * devicePixelRatio), nextImage.getWidth(),
                        leftover);
                g2dTile.drawImage(lastPart, 0, times * capturedHeight, null);
            }

            scrollVerticallyTo(driver, 0);

            resultingImage = tiledImage;
        } else {
            resultingImage = image;
        }
        showScroll(driver);
        showHideElements(driver, false, skipElements);

        ByteArrayOutputStream byteArrayOutputStream = new ByteArrayOutputStream();
        ImageIO.write(resultingImage, "png", byteArrayOutputStream);
        return byteArrayOutputStream.toByteArray();
    }

    private static void hideScroll(WebDriver driver) {
        if (!(driver instanceof JavascriptExecutor javascriptExecutor)) {
            return;
        }
        javascriptExecutor.executeScript("document.documentElement.style.overflow = 'hidden';");
    }

    private static void showScroll(WebDriver driver) {
        if (!(driver instanceof JavascriptExecutor javascriptExecutor)) {
            return;
        }
        javascriptExecutor.executeScript("document.documentElement.style.overflow = 'visible';");
    }

    private static void showHideElements(WebDriver driver, Boolean hide, WebElement... skipElements) {
        if (!(driver instanceof JavascriptExecutor javascriptExecutor)) {
            return;
        }
        String display;
        if (Boolean.TRUE.equals(hide)) {
            display = "none";
        } else {
            display = "block";
        }
        if (skipElements != null) {
            for (WebElement skipElement : skipElements) {
                javascriptExecutor.executeScript("arguments[0].style.display = arguments[1];", skipElement, display);
            }
        }
    }

    private static void scrollVerticallyTo(WebDriver driver, int scroll) {
        if (!(driver instanceof JavascriptExecutor javascriptExecutor)) {
            return;
        }
        javascriptExecutor.executeScript("window.scrollTo(0, arguments[0]);", scroll);
        try {
            waitUntilItIsScrolledToPosition(driver, scroll);
        } catch (Exception e) {
            // this used to throw InterruptedException e, but was changed to the generic
            // exception to resolve the sonar lint comment
        }
    }

    private static void waitUntilItIsScrolledToPosition(WebDriver driver, int scrollPosition)
            throws InterruptedException {
        int time = 250;// SCREENSHOT_FULL_PAGE_SCROLL_TIMEOUT
        boolean isScrolledToPosition = false;
        while (time >= 0 && !isScrolledToPosition) {
            Thread.sleep(50);
            time -= 50;
            isScrolledToPosition = Math.abs(obtainVerticalScrollPosition(driver) - scrollPosition) < 3;
        }
    }

    private static int obtainVerticalScrollPosition(WebDriver driver) {
        if (!(driver instanceof JavascriptExecutor javascriptExecutor)) {
            return 0;
        }
        Object scrollValue = javascriptExecutor.executeScript(
                "return (window.pageYOffset !== undefined) ? window.pageYOffset : (document.documentElement || document.body.parentNode || document.body).scrollTop;");
        if (!(scrollValue instanceof Number number)) {
            return 0;
        }
        return number.intValue();
    }

    /** Captures an MHTML CDP snapshot when supported or falls back to WebDriver page source. */
    public static String capturePageSnapshot(WebDriver driver, Consumer<Exception> failureHandler) {
        if (driver == null) {
            return "";
        }
        if (driver instanceof HasCdp cdp) {
            for (int attempt = 0; attempt < 2; attempt++) {
                try {
                    Map<String, Object> result = cdp.executeCdpCommand("Page.captureSnapshot", Map.of());
                    Object data = result == null ? null : result.get("data");
                    if (data instanceof String snapshot && !snapshot.isBlank()) {
                        return snapshot;
                    }
                    break;
                } catch (RuntimeException exception) {
                    if (attempt == 0) {
                        continue;
                    }
                    ReportManagerHelper.logDiscrete("Resource-complete page snapshot was unavailable; "
                            + "using structural WebDriver page source instead.", Level.DEBUG);
                }
            }
        }
        try {
            return driver.getPageSource();
        } catch (Exception rootCauseException) {
            if (failureHandler != null) {
                failureHandler.accept(rootCauseException);
            }
            return "";
        }
    }
}
