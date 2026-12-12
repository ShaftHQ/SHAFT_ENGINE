package com.shaft.gui.internal.image;

import com.applitools.eyes.AppEnvironment;
import com.applitools.eyes.BatchInfo;
import com.applitools.eyes.ImageMatchSettings;
import com.applitools.eyes.SessionStartInfo;
import com.applitools.eyes.TestResults;
import com.applitools.eyes.exceptions.DiffsFoundException;
import com.applitools.eyes.images.Eyes;
import com.assertthat.selenium_shutterbug.core.CaptureElement;
import com.assertthat.selenium_shutterbug.core.ElementSnapshot;
import com.assertthat.selenium_shutterbug.core.Shutterbug;
import com.assertthat.selenium_shutterbug.utils.image.UnableToCompareImagesException;
import com.shaft.cli.FileActions;
import com.shaft.driver.SHAFT;
import com.shaft.driver.internal.DriverFactory.DriverFactoryHelper;
import com.shaft.gui.image.ImageMatch;
import com.shaft.gui.image.ImageMatchingAlgorithm;
import com.shaft.gui.image.ImageRectangle;
import com.shaft.gui.image.ImageMatchingMode;
import com.shaft.gui.image.ImageTarget;
import com.shaft.properties.internal.Properties;
import nu.pattern.OpenCV;
import org.mockito.MockedConstruction;
import org.mockito.MockedStatic;
import org.mockito.Mockito;
import org.openqa.selenium.By;
import org.openqa.selenium.Platform;
import org.openqa.selenium.UnsupportedCommandException;
import org.openqa.selenium.WebDriver;
import org.testng.Assert;
import org.testng.annotations.AfterMethod;
import org.testng.annotations.BeforeMethod;
import org.testng.annotations.DataProvider;
import org.testng.annotations.Test;

import javax.imageio.ImageIO;
import java.awt.Color;
import java.awt.Font;
import java.awt.Graphics2D;
import java.awt.RenderingHints;
import java.awt.image.BufferedImage;
import java.io.ByteArrayInputStream;
import java.io.ByteArrayOutputStream;
import java.io.File;
import java.io.InputStream;
import java.lang.reflect.Constructor;
import java.lang.reflect.Field;
import java.lang.reflect.InvocationTargetException;
import java.lang.reflect.Method;
import java.lang.reflect.Modifier;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.Map;

import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyDouble;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

public class ImageProcessingActionsCoverageUnitTest {
    private static final FileActions FILE_ACTIONS = FileActions.getInstance(true);
    private static final Path TEMP_ROOT = Path.of("target", "temp", "imageProcessingActionsCoverageUnitTest");

    private Path tempDir;

    @BeforeMethod(alwaysRun = true)
    public void beforeMethod(Method method) throws Exception {
        tempDir = TEMP_ROOT.resolve(method.getName() + "-" + Thread.currentThread().threadId());
        FILE_ACTIONS.deleteFolder(tempDir.toString());
        FILE_ACTIONS.createFolder(tempDir.toString());
        setAiFolderPath(tempDir.toAbsolutePath() + File.separator);
    }

    @AfterMethod(alwaysRun = true)
    public void afterMethod() throws Exception {
        setAiFolderPath(null);
        VisualProcessingProviderRegistry.resetProviderForTesting();
        if (tempDir != null) {
            FILE_ACTIONS.deleteFolder(tempDir.toString());
        }
        Properties.clearForCurrentThread();
    }

    @Test
    public void imageBytesShouldEncodeAndDecodeDeterministicBufferedImage() throws Exception {
        byte[] imageBytes = createPng(12, 9, Color.BLUE);

        BufferedImage decoded = ImageIO.read(new ByteArrayInputStream(imageBytes));
        ByteArrayOutputStream reEncodedOutput = new ByteArrayOutputStream();
        ImageIO.write(decoded, "png", reEncodedOutput);
        BufferedImage reDecoded = ImageIO.read(new ByteArrayInputStream(reEncodedOutput.toByteArray()));

        Assert.assertEquals(decoded.getWidth(), 12);
        Assert.assertEquals(decoded.getHeight(), 9);
        Assert.assertEquals(reDecoded.getWidth(), decoded.getWidth());
        Assert.assertEquals(reDecoded.getHeight(), decoded.getHeight());
        Assert.assertEquals(reDecoded.getRGB(1, 1), decoded.getRGB(1, 1));
    }

    @Test
    public void formatElementLocatorShouldReturnStableCachedHash() throws Exception {
        By locator = By.cssSelector("section[data-id='login'] input[name='email']");

        String firstHash = ImageProcessingActions.formatElementLocatorToImagePath(locator);
        String secondHash = ImageProcessingActions.formatElementLocatorToImagePath(locator);

        Assert.assertEquals(secondHash, firstHash);
        Assert.assertEquals(firstHash.length(), 64);
        Assert.assertTrue(getLocatorHashCache().containsValue(firstHash));
    }

    @Test(dataProvider = "highlightPlatforms")
    public void highlightElementInScreenshotShouldReturnDecodableImageForPlatformBranches(String platform,
                                                                                         String browserName,
                                                                                         String appPackage,
                                                                                         double scalingFactor) throws Exception {
        SHAFT.Properties.platform.set().targetPlatform(platform);
        SHAFT.Properties.mobile.set().browserName(browserName);
        SHAFT.Properties.mobile.set().appPackage(appPackage);
        SHAFT.Properties.visuals.set().screenshotParamsScalingFactor(scalingFactor);

        byte[] highlighted = ImageProcessingActions.highlightElementInScreenshot(
                createPng(90, 90, Color.WHITE),
                new org.openqa.selenium.Rectangle(20, 20, 12, 12),
                Color.RED
        );

        Assert.assertTrue(highlighted.length > 0);
        Assert.assertNotNull(ImageIO.read(new ByteArrayInputStream(highlighted)));
    }

    @DataProvider
    public Object[][] highlightPlatforms() {
        return new Object[][]{
                {Platform.LINUX.name(), "", "", 1.0},
                {Platform.WINDOWS.name(), "", "", 1.25},
                {Platform.MAC.name(), "", "", 1.0},
                {Platform.IOS.name(), "Safari", "", 1.0},
                {Platform.ANDROID.name(), "", "com.android.chrome", 1.0}
        };
    }

    @Test
    // assert-justified: NightlyEvidencePathHardeningUnitTest intentional contract preserves original bytes on undecodable input
    public void highlightElementInScreenshotShouldReturnOriginalBytesForUnsupportedImageBytes() {
        byte[] unsupported = "not-an-image".getBytes(StandardCharsets.UTF_8);
        Assert.assertSame(ImageProcessingActions.highlightElementInScreenshot(
                unsupported,
                new org.openqa.selenium.Rectangle(1, 1, 2, 2),
                Color.GREEN
        ), unsupported);
    }

    @Test
    public void findImageWithinCurrentPageShouldReturnCoordinatesWhenReferenceIsCroppedFromScreenshot() {
        byte[] screenshot = createPatternPng(64, 64, 16, 18, 18, 14, Color.ORANGE);
        byte[] croppedReference = createPng(18, 14, Color.ORANGE);
        Path referenceImage = tempDir.resolve("cropped-reference.png");
        FILE_ACTIONS.writeToFile(referenceImage.toString(), croppedReference);

        List<Integer> coordinates = ImageProcessingActions.findImageWithinCurrentPage(referenceImage.toString(), screenshot);

        Assert.assertFalse(coordinates.isEmpty());
        Assert.assertEquals(coordinates.size(), 2);
    }

    @Test
    public void findImageWithinCurrentPageShouldReturnMatchWhenReportAttachmentFails() {
        // Regression for #3450: a failure while preparing/attaching the highlighted match image to the
        // report must not downgrade an already-successful template match into a "not found" verdict.
        byte[] screenshot = createPatternPng(64, 64, 16, 18, 18, 14, Color.ORANGE);
        byte[] croppedReference = createPng(18, 14, Color.ORANGE);
        Path referenceImage = tempDir.resolve("attachment-failure-reference.png");
        FILE_ACTIONS.writeToFile(referenceImage.toString(), croppedReference);

        try (MockedConstruction<com.shaft.gui.internal.image.ScreenshotManager> ignored = Mockito.mockConstruction(
                com.shaft.gui.internal.image.ScreenshotManager.class,
                (mock, context) -> when(mock.prepareImageForReport(any(), anyString()))
                        .thenThrow(new RuntimeException("forced report-attachment failure")))) {

            List<Integer> coordinates = ImageProcessingActions.findImageWithinCurrentPage(referenceImage.toString(), screenshot);

            Assert.assertFalse(coordinates.isEmpty());
            Assert.assertEquals(coordinates.size(), 2);
        }
    }

    @Test
    public void findImageWithinCurrentPageShouldMatchReferenceCapturedAtLowerDpi() {
        assertScaledReferenceMatch(0.5);
    }

    @Test
    public void findImageWithinCurrentPageShouldMatchReferenceCapturedAtHigherDpi() {
        assertScaledReferenceMatch(1.5);
    }

    @Test
    public void findImageWithinCurrentPageShouldReturnEmptyForInvalidOrEmptyInputs() {
        Path invalidReference = tempDir.resolve("invalid-reference.png");
        FILE_ACTIONS.writeToFile(invalidReference.toString(), "invalid-image");

        Assert.assertTrue(ImageProcessingActions.findImageWithinCurrentPage(invalidReference.toString(), createPng(10, 10, Color.BLACK)).isEmpty());
        Assert.assertTrue(ImageProcessingActions.findImageWithinCurrentPage(invalidReference.toString(), new byte[0]).isEmpty());
        Assert.assertTrue(ImageProcessingActions.findImageWithinCurrentPage(invalidReference.toString(), null).isEmpty());
    }

    @Test
    public void findImageWithinCurrentPageShouldRespectThresholdForNegativeComparison() {
        double impossibleThreshold = 1.1;
        SHAFT.Properties.visuals.set().visualMatchingThreshold(impossibleThreshold);
        Path referenceImage = tempDir.resolve("threshold-reference.png");
        byte[] screenshot = createPatternPng(30, 30, 4, 4, 8, 8, Color.CYAN);
        FILE_ACTIONS.writeToFile(referenceImage.toString(), createPng(8, 8, Color.CYAN));

        Assert.assertTrue(ImageProcessingActions.findImageWithinCurrentPage(referenceImage.toString(), screenshot).isEmpty());
    }

    @Test
    public void referenceImageHelpersShouldReturnMissingAndExistingBaselineImagesFromTempDirectory() throws Exception {
        By locator = By.id("avatar");
        String hashed = ImageProcessingActions.formatElementLocatorToImagePath(locator);
        byte[] referenceBytes = createPng(8, 8, Color.YELLOW);
        byte[] diffBytes = createPng(8, 8, Color.RED);

        Assert.assertNull(ImageProcessingActions.getReferenceImage(locator));
        Assert.assertEquals(ImageProcessingActions.getShutterbugDifferencesImage(locator), new byte[0]);

        FILE_ACTIONS.writeToFile(tempDir.resolve(hashed + ".png").toString(), referenceBytes);
        FILE_ACTIONS.writeToFile(tempDir.resolve(hashed + "_shutterbug.png").toString(), diffBytes);

        Assert.assertEquals(ImageProcessingActions.getReferenceImage(locator), referenceBytes);
        Assert.assertEquals(ImageProcessingActions.getShutterbugDifferencesImage(locator), diffBytes);
    }

    @Test
    public void referenceImageHelperShouldResolveFolderPathWhenUnset() throws Exception {
        setAiFolderPath("");
        By locator = By.id("resolved-folder");
        String hashed = ImageProcessingActions.formatElementLocatorToImagePath(locator);
        byte[] referenceBytes = createPng(6, 6, Color.GREEN);
        FILE_ACTIONS.writeToFile(tempDir.resolve(hashed + ".png").toString(), referenceBytes);

        try (MockedStatic<ScreenshotHelper> screenshotHelperMocked = Mockito.mockStatic(ScreenshotHelper.class)) {
            screenshotHelperMocked.when(ScreenshotHelper::getAiAidedElementIdentificationFolderPath)
                    .thenReturn(tempDir.toAbsolutePath() + File.separator);

            Assert.assertEquals(ImageProcessingActions.getReferenceImage(locator), referenceBytes);
        }
    }

    @Test
    public void compareAgainstBaselineExactOpenCvShouldCreateMissingBaselineAndPass() {
        By locator = By.id("new-open-cv-baseline");
        byte[] screenshot = createPng(14, 14, Color.PINK);

        boolean result = ImageProcessingActions.compareAgainstBaseline(mock(WebDriver.class), locator, screenshot,
                ImageProcessingActions.VisualValidationEngine.EXACT_OPENCV);

        String hashed = ImageProcessingActions.formatElementLocatorToImagePath(locator);
        Assert.assertTrue(result);
        Assert.assertTrue(FILE_ACTIONS.doesFileExist(tempDir.resolve(hashed + ".png").toString()));
    }

    @Test
    public void compareAgainstBaselineExactOpenCvShouldPassAndFailWhenBaselineAlreadyExists() {
        By matchingLocator = By.id("existing-open-cv-match");
        String matchingHash = ImageProcessingActions.formatElementLocatorToImagePath(matchingLocator);
        byte[] reference = createPng(20, 20, Color.GRAY);
        FILE_ACTIONS.writeToFile(tempDir.resolve(matchingHash + ".png").toString(), reference);

        Assert.assertTrue(ImageProcessingActions.compareAgainstBaseline(mock(WebDriver.class), matchingLocator, reference,
                ImageProcessingActions.VisualValidationEngine.EXACT_OPENCV));

        By failingLocator = By.id("existing-open-cv-mismatch");
        String failingHash = ImageProcessingActions.formatElementLocatorToImagePath(failingLocator);
        FILE_ACTIONS.writeToFile(tempDir.resolve(failingHash + ".png").toString(), reference);

        Assert.assertFalse(ImageProcessingActions.compareAgainstBaseline(mock(WebDriver.class), failingLocator, new byte[0],
                ImageProcessingActions.VisualValidationEngine.EXACT_OPENCV));
    }

    @Test
    public void typedImageMatchingShouldReturnEveryOccurrenceWithRichBounds() {
        BufferedImage targetImage = createReferenceTarget(20, 16);
        BufferedImage screenshotImage = createImage(100, 70, Color.WHITE);
        Graphics2D graphics = screenshotImage.createGraphics();
        graphics.drawImage(targetImage, 8, 10, null);
        graphics.drawImage(targetImage, 62, 39, null);
        graphics.dispose();

        ImageTarget target = ImageTarget.fromBytes(encodePng(targetImage)).minimumConfidence(0.95);
        List<ImageMatch> matches = new OpenCvVisualProcessingProvider()
                .findImageMatches(target, encodePng(screenshotImage));

        Assert.assertEquals(matches.size(), 2);
        Assert.assertEquals(matches.get(0).bounds(), new ImageRectangle(8, 10, 20, 16));
        Assert.assertEquals(matches.get(1).bounds(), new ImageRectangle(62, 39, 20, 16));
        Assert.assertTrue(matches.stream().allMatch(match -> match.confidence() >= 0.95));

        IllegalStateException ambiguous = Assert.expectThrows(IllegalStateException.class,
                () -> ImageProcessingActions.findImageWithinCurrentPage(target, encodePng(screenshotImage)));
        Assert.assertTrue(ambiguous.getMessage().startsWith("Image target is ambiguous"));
        Assert.assertTrue(ImageProcessingActions.isImageTargetPresent(target, encodePng(screenshotImage)));
        Assert.assertFalse(ImageProcessingActions.isUniqueImageTargetInView(target, encodePng(screenshotImage)));
        Assert.assertFalse(ImageProcessingActions.isImageTargetPresent(target, new byte[0]));
        Assert.assertTrue(ImageProcessingActions.isImageTargetPresent(target.occurrence(1), encodePng(screenshotImage)));
        Assert.assertTrue(ImageProcessingActions.isUniqueImageTargetInView(target.occurrence(0), encodePng(screenshotImage)));
        Assert.assertFalse(ImageProcessingActions.isImageTargetPresent(target.occurrence(2), encodePng(screenshotImage)));
    }

    @Test
    public void uniqueImageTargetInViewFallsBackToSingleTemplateMatch() {
        ImageTarget target = ImageTarget.fromBytes(encodePng(createImage(8, 8, Color.RED)))
                .matchingMode(ImageMatchingMode.FEATURE);
        byte[] screenshot = encodePng(createImage(20, 20, Color.WHITE));
        ImageMatch uniqueTemplate = new ImageMatch(new ImageRectangle(1, 1, 8, 8), 0.91, 1.0,
                ImageMatchingAlgorithm.TEMPLATE_COLOR, Map.of());
        VisualProcessingProvider provider = mock(VisualProcessingProvider.class);
        when(provider.findImageMatches(any(ImageTarget.class), any())).thenAnswer(invocation -> {
            ImageTarget asked = invocation.getArgument(0);
            return asked.matchingMode() == ImageMatchingMode.TEMPLATE ? List.of(uniqueTemplate) : List.of();
        });
        VisualProcessingProviderRegistry.setProviderForTesting(provider);

        Assert.assertTrue(ImageProcessingActions.isUniqueImageTargetInView(target, screenshot));
        Assert.assertTrue(ImageProcessingActions.isUniqueImageTargetInView(
                target.matchingMode(ImageMatchingMode.AUTO), screenshot));
    }

    @Test
    public void uniqueImageTargetInViewRejectsAmbiguousTemplateFallback() {
        ImageTarget target = ImageTarget.fromBytes(encodePng(createImage(8, 8, Color.BLUE)))
                .matchingMode(ImageMatchingMode.FEATURE);
        byte[] screenshot = encodePng(createImage(40, 20, Color.WHITE));
        ImageMatch first = new ImageMatch(new ImageRectangle(1, 1, 8, 8), 0.91, 1.0,
                ImageMatchingAlgorithm.TEMPLATE_COLOR, Map.of());
        ImageMatch second = new ImageMatch(new ImageRectangle(20, 1, 8, 8), 0.90, 1.0,
                ImageMatchingAlgorithm.TEMPLATE_COLOR, Map.of());
        VisualProcessingProvider provider = mock(VisualProcessingProvider.class);
        when(provider.findImageMatches(any(ImageTarget.class), any())).thenAnswer(invocation -> {
            ImageTarget asked = invocation.getArgument(0);
            return asked.matchingMode() == ImageMatchingMode.TEMPLATE ? List.of(first, second) : List.of();
        });
        VisualProcessingProviderRegistry.setProviderForTesting(provider);

        Assert.assertFalse(ImageProcessingActions.isUniqueImageTargetInView(target, screenshot));
    }

    @Test
    public void uniqueImageTargetInViewDoesNotFallbackWhenFeatureIsAmbiguous() {
        ImageTarget target = ImageTarget.fromBytes(encodePng(createImage(8, 8, Color.GREEN)))
                .matchingMode(ImageMatchingMode.FEATURE);
        byte[] screenshot = encodePng(createImage(40, 20, Color.WHITE));
        ImageMatch featureOne = new ImageMatch(new ImageRectangle(1, 1, 8, 8), 0.91, 1.0,
                ImageMatchingAlgorithm.FEATURE_HOMOGRAPHY, Map.of());
        ImageMatch featureTwo = new ImageMatch(new ImageRectangle(20, 1, 8, 8), 0.90, 1.0,
                ImageMatchingAlgorithm.FEATURE_HOMOGRAPHY, Map.of());
        ImageMatch uniqueTemplate = new ImageMatch(new ImageRectangle(1, 1, 8, 8), 0.95, 1.0,
                ImageMatchingAlgorithm.TEMPLATE_COLOR, Map.of());
        VisualProcessingProvider provider = mock(VisualProcessingProvider.class);
        when(provider.findImageMatches(any(ImageTarget.class), any())).thenAnswer(invocation -> {
            ImageTarget asked = invocation.getArgument(0);
            return asked.matchingMode() == ImageMatchingMode.TEMPLATE
                    ? List.of(uniqueTemplate)
                    : List.of(featureOne, featureTwo);
        });
        VisualProcessingProviderRegistry.setProviderForTesting(provider);

        Assert.assertFalse(ImageProcessingActions.isUniqueImageTargetInView(target, screenshot));
    }

    @Test
    public void uniqueAutoMatchShouldRequireTemplateConfirmation() {
        ImageTarget target = ImageTarget.fromBytes(encodePng(createImage(8, 8, Color.ORANGE)))
                .matchingMode(ImageMatchingMode.AUTO);
        byte[] screenshot = encodePng(createImage(40, 20, Color.WHITE));
        ImageMatch featureLookalike = new ImageMatch(new ImageRectangle(1, 1, 8, 8), 0.91, 1.0,
                ImageMatchingAlgorithm.FEATURE_HOMOGRAPHY, Map.of("fixture", "lookalike"));
        VisualProcessingProvider provider = mock(VisualProcessingProvider.class);
        when(provider.findImageMatches(any(ImageTarget.class), any())).thenAnswer(invocation -> {
            ImageTarget asked = invocation.getArgument(0);
            return asked.matchingMode() == ImageMatchingMode.TEMPLATE
                    ? List.of()
                    : List.of(featureLookalike);
        });
        VisualProcessingProviderRegistry.setProviderForTesting(provider);

        Assert.assertFalse(ImageProcessingActions.isUniqueImageTargetInView(target, screenshot));
    }

    @Test
    public void groupEighteenCropShouldNotBeUniqueOnGroupZeroThroughEleven() throws Exception {
        BufferedImage crop = groupRow("Group 18");
        BufferedImage screenshot = createImage(320, 520, Color.WHITE);
        Graphics2D graphics = screenshot.createGraphics();
        try {
            graphics.setColor(Color.WHITE);
            graphics.fillRect(0, 0, 320, 520);
            for (int group = 0; group <= 11; group++) {
                graphics.drawImage(groupRow("Group " + group), 16, 12 + group * 40, null);
            }
        } finally {
            graphics.dispose();
        }
        ImageTarget target = ImageTarget.fromBytes(encodePng(crop)).matchingMode(ImageMatchingMode.AUTO);
        Assert.assertFalse(ImageProcessingActions.isUniqueImageTargetInView(target, encodePng(screenshot)));
    }

    @Test
    public void groupEighteenCropShouldBeUniqueWhenThatRowIsOnScreen() throws Exception {
        BufferedImage crop = groupRow("Group 18");
        BufferedImage screenshot = createImage(320, 520, Color.WHITE);
        Graphics2D graphics = screenshot.createGraphics();
        try {
            graphics.setColor(Color.WHITE);
            graphics.fillRect(0, 0, 320, 520);
            for (int index = 0; index <= 11; index++) {
                int group = 8 + index;
                BufferedImage row = group == 18 ? crop : groupRow("Group " + group);
                graphics.drawImage(row, 16, 12 + index * 40, null);
            }
        } finally {
            graphics.dispose();
        }
        ImageTarget target = ImageTarget.fromBytes(encodePng(crop)).matchingMode(ImageMatchingMode.AUTO);
        Assert.assertTrue(ImageProcessingActions.isUniqueImageTargetInView(target, encodePng(screenshot)));
    }

    @Test
    public void typedImageMatchingShouldKeepOverlappingOccurrencesAtDifferentScales() {
        BufferedImage targetImage = createReferenceTarget(20, 16);
        BufferedImage screenshotImage = createImage(90, 60, Color.WHITE);
        Graphics2D graphics = screenshotImage.createGraphics();
        graphics.drawImage(targetImage, 18, 10, 30, 24, null);
        graphics.drawImage(targetImage, 10, 10, null);
        graphics.dispose();

        List<ImageMatch> matches = new OpenCvVisualProcessingProvider().findImageMatches(
                ImageTarget.fromBytes(encodePng(targetImage)).minimumConfidence(0.70), encodePng(screenshotImage));

        ImageRectangle smallExpected = new ImageRectangle(10, 10, 20, 16);
        ImageRectangle largeExpected = new ImageRectangle(18, 10, 30, 24);
        Assert.assertTrue(matches.size() >= 2, matches.toString());
        Assert.assertTrue(java.util.stream.IntStream.range(0, matches.size()).anyMatch(firstIndex ->
                java.util.stream.IntStream.range(0, matches.size()).anyMatch(secondIndex ->
                        firstIndex != secondIndex
                                && intersectionOverUnion(matches.get(firstIndex).bounds(), smallExpected) >= 0.50
                                && intersectionOverUnion(matches.get(secondIndex).bounds(), largeExpected) >= 0.50)),
                matches.toString());
    }

    @Test
    public void typedImageMatchingShouldHonorSearchRegionAndOccurrence() {
        BufferedImage targetImage = createReferenceTarget(20, 16);
        BufferedImage screenshotImage = createImage(100, 70, Color.WHITE);
        Graphics2D graphics = screenshotImage.createGraphics();
        graphics.drawImage(targetImage, 8, 10, null);
        graphics.drawImage(targetImage, 62, 39, null);
        graphics.dispose();
        byte[] screenshot = encodePng(screenshotImage);

        ImageTarget target = ImageTarget.fromBytes(encodePng(targetImage))
                .minimumConfidence(0.95)
                .within(new ImageRectangle(50, 30, 50, 40));
        List<ImageMatch> matches = new OpenCvVisualProcessingProvider().findImageMatches(target, screenshot);

        Assert.assertEquals(matches.size(), 1);
        Assert.assertEquals(matches.get(0).bounds(), new ImageRectangle(62, 39, 20, 16));
    }

    @Test
    public void typedImageMatchingShouldUseAlphaMaskAndIgnoreHiddenRgb() {
        BufferedImage targetImage = new BufferedImage(24, 20, BufferedImage.TYPE_INT_ARGB);
        for (int y = 0; y < targetImage.getHeight(); y++) {
            for (int x = 0; x < targetImage.getWidth(); x++) {
                targetImage.setRGB(x, y, 0x00ff0000);
            }
        }
        Graphics2D targetGraphics = targetImage.createGraphics();
        drawReferenceTarget(targetGraphics, 5, 4, 14, 12);
        targetGraphics.dispose();
        BufferedImage screenshotImage = createImage(80, 60, Color.CYAN);
        Graphics2D screenshotGraphics = screenshotImage.createGraphics();
        screenshotGraphics.drawImage(targetImage, 31, 22, null);
        screenshotGraphics.dispose();

        List<ImageMatch> matches = new OpenCvVisualProcessingProvider().findImageMatches(
                ImageTarget.fromBytes(encodePng(targetImage)).minimumConfidence(0.98),
                encodePng(screenshotImage));

        Assert.assertFalse(matches.isEmpty());
        Assert.assertEquals(matches.get(0).bounds(), new ImageRectangle(31, 22, 24, 20));
    }

    @Test
    public void typedImageMatchingShouldHandleFlatTemplatesWithoutFalsePerfectMatches() {
        BufferedImage screenshotImage = createImage(50, 40, Color.WHITE);
        Graphics2D graphics = screenshotImage.createGraphics();
        graphics.setColor(Color.BLACK);
        graphics.fillRect(17, 13, 8, 8);
        graphics.dispose();
        OpenCvVisualProcessingProvider provider = new OpenCvVisualProcessingProvider();

        List<ImageMatch> positive = provider.findImageMatches(
                ImageTarget.fromBytes(createPng(8, 8, Color.BLACK)).minimumConfidence(0.999),
                encodePng(screenshotImage));
        List<ImageMatch> negative = provider.findImageMatches(
                ImageTarget.fromBytes(createPng(8, 8, Color.RED)).minimumConfidence(0.999),
                encodePng(screenshotImage));

        Assert.assertTrue(positive.stream().anyMatch(match -> match.bounds().x() == 17 && match.bounds().y() == 13));
        Assert.assertTrue(negative.isEmpty());
    }

    @Test
    public void typedImageMatchingShouldRejectIsoluminantWrongColorAtDefaultThreshold() {
        BufferedImage screenshotImage = createImage(50, 40, Color.WHITE);
        Graphics2D graphics = screenshotImage.createGraphics();
        graphics.setColor(new Color(0, 130, 0));
        graphics.fillRect(17, 13, 8, 8);
        graphics.dispose();

        List<ImageMatch> matches = new OpenCvVisualProcessingProvider().findImageMatches(
                ImageTarget.fromBytes(createPng(8, 8, Color.RED)), encodePng(screenshotImage));

        Assert.assertTrue(matches.isEmpty());
    }

    @Test
    public void explicitFeatureModeShouldLocateRotatedDetailedTarget() {
        BufferedImage targetImage = createFeatureTarget(100, 80);
        BufferedImage screenshot = createImage(260, 210, Color.WHITE);
        Graphics2D graphics = screenshot.createGraphics();
        graphics.translate(130, 105);
        graphics.rotate(Math.toRadians(12));
        graphics.drawImage(targetImage, -50, -40, null);
        graphics.dispose();
        ImageTarget target = ImageTarget.fromBytes(encodePng(targetImage))
                .matchingMode(ImageMatchingMode.FEATURE);

        List<ImageMatch> matches = new OpenCvVisualProcessingProvider().findImageMatches(target, encodePng(screenshot));

        Assert.assertEquals(matches.size(), 1);
        Assert.assertEquals(matches.get(0).algorithm(), com.shaft.gui.image.ImageMatchingAlgorithm.FEATURE_HOMOGRAPHY);
        Assert.assertTrue(Math.abs(matches.get(0).centerX() - 130) < 12);
        Assert.assertTrue(Math.abs(matches.get(0).centerY() - 105) < 12);
    }

    @Test
    public void featureModeShouldAcceptGrayscaleReferences() {
        BufferedImage color = createFeatureTarget(100, 80);
        BufferedImage gray = new BufferedImage(100, 80, BufferedImage.TYPE_BYTE_GRAY);
        Graphics2D grayGraphics = gray.createGraphics();
        grayGraphics.drawImage(color, 0, 0, null);
        grayGraphics.dispose();
        ImageTarget target = ImageTarget.fromBytes(encodePng(gray)).matchingMode(ImageMatchingMode.FEATURE);

        List<ImageMatch> matches = new OpenCvVisualProcessingProvider().findImageMatches(target,
                encodePng(rotatedScreenshot(gray, 12)));

        Assert.assertEquals(matches.size(), 1);
    }

    @Test
    public void featureModeShouldIgnoreHiddenRgbUnderTransparentPadding() {
        BufferedImage redHidden = transparentFeatureTarget(120, 100, 0x00ff0000);
        BufferedImage blueHidden = transparentFeatureTarget(120, 100, 0x000000ff);
        byte[] screenshot = encodePng(rotatedScreenshot(redHidden, 12));
        OpenCvVisualProcessingProvider provider = new OpenCvVisualProcessingProvider();

        List<ImageMatch> first = provider.findImageMatches(ImageTarget.fromBytes(encodePng(redHidden))
                .matchingMode(ImageMatchingMode.FEATURE), screenshot);
        List<ImageMatch> second = provider.findImageMatches(ImageTarget.fromBytes(encodePng(blueHidden))
                .matchingMode(ImageMatchingMode.FEATURE), screenshot);

        Assert.assertEquals(first.size(), 1);
        Assert.assertEquals(second.size(), 1);
        Assert.assertTrue(Math.abs(first.get(0).centerX() - second.get(0).centerX()) < 3);
    }

    @Test
    public void autoModeShouldUseFeatureFallbackAtDefaultThreshold() {
        BufferedImage targetImage = createFeatureTarget(100, 80);

        List<ImageMatch> matches = new OpenCvVisualProcessingProvider().findImageMatches(
                ImageTarget.fromBytes(encodePng(targetImage)), encodePng(rotatedScreenshot(targetImage, 25)));

        Assert.assertEquals(matches.size(), 1);
        Assert.assertEquals(matches.get(0).algorithm(), com.shaft.gui.image.ImageMatchingAlgorithm.FEATURE_HOMOGRAPHY);
    }

    @Test
    public void featureModeShouldFailClosedForLaterOccurrence() {
        BufferedImage targetImage = createFeatureTarget(100, 80);
        ImageTarget target = ImageTarget.fromBytes(encodePng(targetImage))
                .matchingMode(ImageMatchingMode.FEATURE).occurrence(1);

        Assert.expectThrows(UnsupportedOperationException.class,
                () -> new OpenCvVisualProcessingProvider().findImageMatches(target,
                        encodePng(rotatedScreenshot(targetImage, 12))));
    }

    @Test
    public void featureModeShouldRejectRepeatedLocalizedFragments() {
        BufferedImage target = createFeatureTarget(100, 80);
        BufferedImage fragment = target.getSubimage(35, 25, 25, 20);
        BufferedImage screenshot = createImage(260, 210, Color.WHITE);
        Graphics2D graphics = screenshot.createGraphics();
        for (int y = 20; y < 180; y += 40) for (int x = 20; x < 230; x += 45) {
            graphics.drawImage(fragment, x, y, null);
        }
        graphics.dispose();

        List<ImageMatch> matches = new OpenCvVisualProcessingProvider().findImageMatches(
                ImageTarget.fromBytes(encodePng(target)).matchingMode(ImageMatchingMode.FEATURE),
                encodePng(screenshot));

        Assert.assertTrue(matches.isEmpty());
    }

    @Test
    public void compareAgainstBaselineExactOpenCvShouldRejectBaselineContainedInsideLargerActualImage() {
        By locator = By.id("open-cv-exact-containment-regression");
        String hash = ImageProcessingActions.formatElementLocatorToImagePath(locator);
        byte[] reference = createPng(20, 20, Color.GRAY);
        FILE_ACTIONS.writeToFile(tempDir.resolve(hash + ".png").toString(), reference);

        BufferedImage largerActual = new BufferedImage(40, 40, BufferedImage.TYPE_INT_RGB);
        Graphics2D graphics = largerActual.createGraphics();
        graphics.setColor(Color.WHITE);
        graphics.fillRect(0, 0, 40, 40);
        graphics.setColor(Color.GRAY);
        graphics.fillRect(10, 10, 20, 20);
        graphics.dispose();

        Assert.assertFalse(ImageProcessingActions.compareAgainstBaseline(mock(WebDriver.class), locator,
                        encodePng(largerActual), ImageProcessingActions.VisualValidationEngine.EXACT_OPENCV),
                "EXACT_OPENCV must compare the complete image instead of accepting template containment.");
    }

    @Test
    public void compareAgainstBaselineExactOpenCvShouldRejectOneChangedPixelAtEqualDimensions() {
        By locator = By.id("open-cv-exact-one-pixel-regression");
        String hash = ImageProcessingActions.formatElementLocatorToImagePath(locator);
        byte[] reference = createPng(20, 20, Color.GRAY);
        FILE_ACTIONS.writeToFile(tempDir.resolve(hash + ".png").toString(), reference);

        BufferedImage actual = createImage(20, 20, Color.GRAY);
        actual.setRGB(10, 10, Color.RED.getRGB());

        Assert.assertFalse(ImageProcessingActions.compareAgainstBaseline(mock(WebDriver.class), locator,
                encodePng(actual), ImageProcessingActions.VisualValidationEngine.EXACT_OPENCV));
    }

    @Test
    public void compareAgainstBaselineExactOpenCvShouldRejectOneChangedAlphaValue() {
        By locator = By.id("open-cv-exact-alpha-regression");
        String hash = ImageProcessingActions.formatElementLocatorToImagePath(locator);
        BufferedImage reference = createArgbImage(20, 20, new Color(20, 40, 60, 255));
        FILE_ACTIONS.writeToFile(tempDir.resolve(hash + ".png").toString(), encodePng(reference));

        BufferedImage actual = createArgbImage(20, 20, new Color(20, 40, 60, 255));
        actual.setRGB(10, 10, new Color(20, 40, 60, 128).getRGB());

        Assert.assertFalse(ImageProcessingActions.compareAgainstBaseline(mock(WebDriver.class), locator,
                encodePng(actual), ImageProcessingActions.VisualValidationEngine.EXACT_OPENCV));
    }

    @Test
    public void compareAgainstBaselineExactShutterbugShouldCreateMissingReference() {
        By locator = By.id("new-shutterbug-baseline");
        byte[] screenshot = createPng(12, 12, Color.ORANGE);

        boolean result = ImageProcessingActions.compareAgainstBaseline(mock(WebDriver.class), locator, screenshot,
                ImageProcessingActions.VisualValidationEngine.EXACT_SHUTTERBUG);

        String hashed = ImageProcessingActions.formatElementLocatorToImagePath(locator);
        Assert.assertTrue(result);
        Assert.assertTrue(FILE_ACTIONS.doesFileExist(tempDir.resolve(hashed + ".png").toString()));
    }

    @Test
    public void compareAgainstBaselineExactShutterbugShouldReturnExistingComparisonResultAndHandleIOException() throws Exception {
        By positiveLocator = By.id("existing-shutterbug-positive");
        String positiveHash = ImageProcessingActions.formatElementLocatorToImagePath(positiveLocator);
        byte[] screenshot = createPng(12, 12, Color.MAGENTA);
        FILE_ACTIONS.writeToFile(tempDir.resolve(positiveHash + ".png").toString(), screenshot);
        ElementSnapshot positiveSnapshot = mock(ElementSnapshot.class);
        when(positiveSnapshot.equalsWithDiff(anyString(), anyString(), anyDouble())).thenReturn(true);

        By negativeLocator = By.id("existing-shutterbug-io-negative");
        String negativeHash = ImageProcessingActions.formatElementLocatorToImagePath(negativeLocator);
        FILE_ACTIONS.writeToFile(tempDir.resolve(negativeHash + ".png").toString(), screenshot);
        ElementSnapshot negativeSnapshot = mock(ElementSnapshot.class);
        when(negativeSnapshot.equalsWithDiff(anyString(), anyString(), anyDouble())).thenThrow(new java.io.IOException("forced"));

        try (MockedStatic<Shutterbug> shutterbugMocked = Mockito.mockStatic(Shutterbug.class)) {
            shutterbugMocked.when(() -> Shutterbug.shootElement(any(WebDriver.class), Mockito.eq(positiveLocator), Mockito.eq(CaptureElement.VIEWPORT), Mockito.eq(true)))
                    .thenReturn(positiveSnapshot);
            shutterbugMocked.when(() -> Shutterbug.shootElement(any(WebDriver.class), Mockito.eq(negativeLocator), Mockito.eq(CaptureElement.VIEWPORT), Mockito.eq(true)))
                    .thenReturn(negativeSnapshot);

            Assert.assertTrue(ImageProcessingActions.compareAgainstBaseline(mock(WebDriver.class), positiveLocator, screenshot,
                    ImageProcessingActions.VisualValidationEngine.EXACT_SHUTTERBUG));
            Assert.assertFalse(ImageProcessingActions.compareAgainstBaseline(mock(WebDriver.class), negativeLocator, screenshot,
                    ImageProcessingActions.VisualValidationEngine.EXACT_SHUTTERBUG));
        }
    }

    @Test
    public void compareAgainstBaselineExactShutterbugShouldFallbackToOpenCvForUnsupportedComparison() throws Exception {
        By locator = By.id("fallback-shutterbug");
        String hashed = ImageProcessingActions.formatElementLocatorToImagePath(locator);
        byte[] screenshot = createPng(12, 12, Color.CYAN);
        FILE_ACTIONS.writeToFile(tempDir.resolve(hashed + ".png").toString(), screenshot);

        ElementSnapshot snapshot = mock(ElementSnapshot.class);
        when(snapshot.equalsWithDiff(anyString(), anyString(), anyDouble()))
                .thenThrow(new UnableToCompareImagesException("dimensions mismatch"));

        try (MockedStatic<Shutterbug> shutterbugMocked = Mockito.mockStatic(Shutterbug.class)) {
            shutterbugMocked.when(() -> Shutterbug.shootElement(any(WebDriver.class), Mockito.eq(locator), Mockito.eq(CaptureElement.VIEWPORT), Mockito.eq(true)))
                    .thenReturn(snapshot);

            Assert.assertTrue(ImageProcessingActions.compareAgainstBaseline(mock(WebDriver.class), locator, screenshot,
                    ImageProcessingActions.VisualValidationEngine.EXACT_SHUTTERBUG));
        }
    }

    @Test
    public void compareAgainstBaselineExactShutterbugShouldFallbackToOpenCvForUnsupportedCommand() throws Exception {
        By locator = By.id("fallback-unsupported-command");
        String hashed = ImageProcessingActions.formatElementLocatorToImagePath(locator);
        byte[] screenshot = createPng(12, 12, Color.BLUE);
        FILE_ACTIONS.writeToFile(tempDir.resolve(hashed + ".png").toString(), screenshot);

        ElementSnapshot snapshot = mock(ElementSnapshot.class);
        when(snapshot.equalsWithDiff(anyString(), anyString(), anyDouble()))
                .thenThrow(new UnsupportedCommandException("unsupported"));

        try (MockedStatic<Shutterbug> shutterbugMocked = Mockito.mockStatic(Shutterbug.class)) {
            shutterbugMocked.when(() -> Shutterbug.shootElement(any(WebDriver.class), Mockito.eq(locator), Mockito.eq(CaptureElement.VIEWPORT), Mockito.eq(true)))
                    .thenReturn(snapshot);

            Assert.assertTrue(ImageProcessingActions.compareAgainstBaseline(mock(WebDriver.class), locator, screenshot,
                    ImageProcessingActions.VisualValidationEngine.EXACT_SHUTTERBUG));
        }
    }

    @Test(dataProvider = "eyesEngines")
    public void compareAgainstBaselineEyesShouldPassForNewOrPassedResults(ImageProcessingActions.VisualValidationEngine engine,
                                                                          boolean newResult,
                                                                          boolean passedResult) {
        TestResults testResults = mock(TestResults.class);
        when(testResults.isNew()).thenReturn(newResult);
        when(testResults.isPassed()).thenReturn(passedResult);

        try (MockedConstruction<Eyes> ignored = Mockito.mockConstruction(Eyes.class, (mock, context) -> when(mock.close()).thenReturn(testResults))) {
            Assert.assertTrue(ImageProcessingActions.compareAgainstBaseline(mock(WebDriver.class), By.id("eyes-" + engine.name()),
                    createPng(10, 10, Color.LIGHT_GRAY), engine));
        }
    }

    @DataProvider
    public Object[][] eyesEngines() {
        return new Object[][]{
                {ImageProcessingActions.VisualValidationEngine.EXACT_EYES, false, true},
                {ImageProcessingActions.VisualValidationEngine.STRICT_EYES, true, false},
                {ImageProcessingActions.VisualValidationEngine.CONTENT_EYES, true, true},
                {ImageProcessingActions.VisualValidationEngine.LAYOUT_EYES, false, true}
        };
    }

    @Test
    public void compareAgainstBaselineEyesShouldReturnFalseForDiffsFoundAndUseMobileHostBranches() {
        SessionStartInfo sessionStartInfo = new SessionStartInfo("agent", null, "app", "version", "scenario", new BatchInfo("batch"),
                null, null, new AppEnvironment(), new ImageMatchSettings(), null, null, null, null, Collections.emptyList());
        DiffsFoundException diffsFoundException = new DiffsFoundException(mock(TestResults.class), sessionStartInfo);

        try (MockedStatic<DriverFactoryHelper> driverFactoryMocked = Mockito.mockStatic(DriverFactoryHelper.class);
             MockedConstruction<Eyes> ignored = Mockito.mockConstruction(Eyes.class, (mock, context) -> when(mock.close()).thenThrow(diffsFoundException))) {
            driverFactoryMocked.when(DriverFactoryHelper::isMobileNativeExecution).thenReturn(true);
            driverFactoryMocked.when(DriverFactoryHelper::isMobileWebExecution).thenReturn(false);

            Assert.assertFalse(ImageProcessingActions.compareAgainstBaseline(mock(WebDriver.class), By.id("eyes-diff"),
                    createPng(10, 10, Color.DARK_GRAY), ImageProcessingActions.VisualValidationEngine.STRICT_EYES));
        }

        TestResults testResults = mock(TestResults.class);
        when(testResults.isNew()).thenReturn(true);
        try (MockedStatic<DriverFactoryHelper> driverFactoryMocked = Mockito.mockStatic(DriverFactoryHelper.class);
             MockedConstruction<Eyes> ignored = Mockito.mockConstruction(Eyes.class, (mock, context) -> when(mock.close()).thenReturn(testResults))) {
            driverFactoryMocked.when(DriverFactoryHelper::isMobileNativeExecution).thenReturn(false);
            driverFactoryMocked.when(DriverFactoryHelper::isMobileWebExecution).thenReturn(true);

            Assert.assertTrue(ImageProcessingActions.compareAgainstBaseline(mock(WebDriver.class), By.id("eyes-mobile-web"),
                    createPng(10, 10, Color.DARK_GRAY), ImageProcessingActions.VisualValidationEngine.LAYOUT_EYES));
        }
    }

    @Test
    public void compareImageFoldersShouldHandleMatchingMismatchingAndInvalidFolders() {
        Path matchingReference = tempDir.resolve("matching-reference");
        Path matchingTest = tempDir.resolve("matching-test");
        FILE_ACTIONS.createFolder(matchingReference.toString());
        FILE_ACTIONS.createFolder(matchingTest.toString());
        byte[] image = createPng(16, 16, Color.BLUE);
        FILE_ACTIONS.writeToFile(matchingReference.resolve("one.png").toString(), image);
        FILE_ACTIONS.writeToFile(matchingTest.resolve("one.png").toString(), image);

        ImageProcessingActions.compareImageFolders(matchingReference.toString(), matchingTest.toString(), 100);
        Assert.assertFalse(FILE_ACTIONS.doesFileExist(matchingTest.resolve("failedImagesDirectory").toString()));

        Path resizedReference = tempDir.resolve("resized-reference");
        Path resizedTest = tempDir.resolve("resized-test");
        FILE_ACTIONS.createFolder(resizedReference.toString());
        FILE_ACTIONS.createFolder(resizedTest.toString());
        FILE_ACTIONS.writeToFile(resizedReference.resolve("one.png").toString(), createPng(16, 16, Color.BLUE));
        FILE_ACTIONS.writeToFile(resizedTest.resolve("one.png").toString(), createPng(18, 18, Color.BLUE));

        ImageProcessingActions.compareImageFolders(resizedReference.toString(), resizedTest.toString(), 0);
        Assert.assertFalse(FILE_ACTIONS.doesFileExist(resizedTest.resolve("failedImagesDirectory").toString()));
    }


    @Test
    public void coreImageProcessingDescriptorsShouldNotExposeOpenCvTypes() {
        boolean exposesOpenCvTypes = Arrays.stream(ImageProcessingActions.class.getDeclaredMethods())
                .flatMap(method -> java.util.stream.Stream.concat(
                        java.util.stream.Stream.of(method.getReturnType()),
                        Arrays.stream(method.getParameterTypes())))
                .map(Class::getName)
                .anyMatch(typeName -> typeName.startsWith("org.opencv") || typeName.startsWith("nu.pattern"));

        Assert.assertFalse(exposesOpenCvTypes);
    }

    @Test
    public void coreImageProcessingClassShouldLoadWhenOpenCvIsBlocked() throws Exception {
        ClassLoader blockingLoader = new OpenCvBlockingClassLoader(ImageProcessingActions.class.getClassLoader());

        Class<?> imageProcessingClass = Class.forName(ImageProcessingActions.class.getName(), false, blockingLoader);

        Assert.assertEquals(imageProcessingClass.getName(), ImageProcessingActions.class.getName());
        Assert.assertTrue(Modifier.isPublic(imageProcessingClass.getModifiers()));
        Assert.assertEquals(imageProcessingClass.getDeclaredMethod("formatElementLocatorToImagePath", By.class)
                .getReturnType(), String.class);
    }

    @Test
    public void missingVisualProviderShouldReportFutureShaftVisualCoordinate() {
        VisualProcessingProviderRegistry.setProviderForTesting(null);

        IllegalStateException exception = Assert.expectThrows(IllegalStateException.class,
                () -> ImageProcessingActions.findImageWithinCurrentPage("reference.png", createPng(4, 4, Color.WHITE)));

        Assert.assertTrue(exception.getMessage().contains("io.github.shafthq:shaft-visual"));
    }

    @Test
    public void providerOverrideShouldKeepOptionalVisualDiscoveryDeterministic() {
        VisualProcessingProvider provider = mock(VisualProcessingProvider.class);
        when(provider.findImageWithinCurrentPage(anyString(), any())).thenReturn(List.of(1, 2));
        VisualProcessingProviderRegistry.setProviderForTesting(provider);

        Assert.assertEquals(ImageProcessingActions.findImageWithinCurrentPage("reference.png", new byte[]{1}), List.of(1, 2));
    }

    @Test
    public void loadOpenCvShouldSwitchHighlightingToJavaScriptWhenLoadingFails() {
        try (MockedStatic<OpenCV> openCvMocked = Mockito.mockStatic(OpenCV.class)) {
            openCvMocked.when(OpenCV::loadLocally).thenThrow(new RuntimeException("forced"));

            ImageProcessingActions.loadOpenCV();

            Assert.assertEquals(SHAFT.Properties.visuals.screenshotParamsHighlightMethod(), "JavaScript");
        }
    }

    @Test
    public void privateConstructorShouldThrowUtilityClassException() throws Exception {
        Constructor<ImageProcessingActions> constructor = ImageProcessingActions.class.getDeclaredConstructor();
        constructor.setAccessible(true);

        InvocationTargetException exception = Assert.expectThrows(InvocationTargetException.class, constructor::newInstance);

        Assert.assertTrue(exception.getTargetException() instanceof IllegalStateException);
        Assert.assertEquals(exception.getTargetException().getMessage(), "Utility class");
    }

    @SuppressWarnings("unchecked")
    private static Map<String, String> getLocatorHashCache() throws Exception {
        Field mapField = ImageProcessingActions.class.getDeclaredField("locatorHashMapping");
        mapField.setAccessible(true);
        return (Map<String, String>) mapField.get(null);
    }

    private static void setAiFolderPath(String value) throws Exception {
        Field aiFolderPathField = ImageProcessingActions.class.getDeclaredField("aiFolderPath");
        aiFolderPathField.setAccessible(true);
        @SuppressWarnings("unchecked")
        ThreadLocal<String> aiFolderPath = (ThreadLocal<String>) aiFolderPathField.get(null);
        if (value == null) {
            aiFolderPath.remove();
        } else {
            aiFolderPath.set(value);
        }
    }

    private static byte[] createPng(int width, int height, Color color) {
        return encodePng(createImage(width, height, color));
    }

    private static double intersectionOverUnion(ImageRectangle first, ImageRectangle second) {
        int left = Math.max(first.x(), second.x());
        int top = Math.max(first.y(), second.y());
        int right = Math.min(first.x() + first.width(), second.x() + second.width());
        int bottom = Math.min(first.y() + first.height(), second.y() + second.height());
        long intersection = (long) Math.max(0, right - left) * Math.max(0, bottom - top);
        long union = (long) first.width() * first.height() + (long) second.width() * second.height() - intersection;
        return (double) intersection / union;
    }

    private static byte[] createPatternPng(int width, int height, int x, int y, int cropWidth, int cropHeight, Color cropColor) {
        BufferedImage image = createImage(width, height, Color.WHITE);
        Graphics2D graphics = image.createGraphics();
        graphics.setColor(Color.BLACK);
        graphics.drawRect(0, 0, width - 1, height - 1);
        graphics.setColor(cropColor);
        graphics.fillRect(x, y, cropWidth, cropHeight);
        graphics.dispose();
        return encodePng(image);
    }

    private void assertScaledReferenceMatch(double referenceScale) {
        int targetX = 26;
        int targetY = 22;
        int targetWidth = 36;
        int targetHeight = 24;
        Path referenceImage = tempDir.resolve("scaled-reference-" + referenceScale + ".png");
        FILE_ACTIONS.writeToFile(referenceImage.toString(), encodePng(scaleImage(createReferenceTarget(targetWidth, targetHeight), referenceScale)));

        List<Integer> coordinates = ImageProcessingActions.findImageWithinCurrentPage(
                referenceImage.toString(),
                encodePng(createScreenshotWithReferenceTarget(96, 80, targetX, targetY, targetWidth, targetHeight)));

        Assert.assertFalse(coordinates.isEmpty());
        Assert.assertEquals(coordinates.size(), 2);
        Assert.assertTrue(Math.abs(coordinates.get(0) - (targetX + targetWidth / 2)) <= 3);
        Assert.assertTrue(Math.abs(coordinates.get(1) - (targetY + targetHeight / 2)) <= 3);
    }

    private static BufferedImage createScreenshotWithReferenceTarget(int width, int height, int x, int y,
                                                                    int targetWidth, int targetHeight) {
        BufferedImage image = createImage(width, height, Color.WHITE);
        Graphics2D graphics = image.createGraphics();
        drawReferenceTarget(graphics, x, y, targetWidth, targetHeight);
        graphics.dispose();
        return image;
    }

    private static BufferedImage createReferenceTarget(int width, int height) {
        BufferedImage image = createImage(width, height, Color.WHITE);
        Graphics2D graphics = image.createGraphics();
        drawReferenceTarget(graphics, 0, 0, width, height);
        graphics.dispose();
        return image;
    }

    private static void drawReferenceTarget(Graphics2D graphics, int x, int y, int width, int height) {
        graphics.setColor(Color.YELLOW);
        graphics.fillRect(x, y, width, height);
        graphics.setColor(Color.BLACK);
        graphics.drawRect(x, y, width - 1, height - 1);
        graphics.drawLine(x + 3, y + 3, x + width - 4, y + height - 4);
        graphics.drawLine(x + width - 4, y + 3, x + 3, y + height - 4);
        graphics.setColor(Color.BLUE);
        graphics.fillOval(x + width / 3, y + height / 4, width / 3, height / 2);
    }

    private static BufferedImage scaleImage(BufferedImage source, double scale) {
        int width = Math.max(1, (int) Math.round(source.getWidth() * scale));
        int height = Math.max(1, (int) Math.round(source.getHeight() * scale));
        BufferedImage scaled = new BufferedImage(width, height, BufferedImage.TYPE_INT_RGB);
        Graphics2D graphics = scaled.createGraphics();
        graphics.drawImage(source, 0, 0, width, height, null);
        graphics.dispose();
        return scaled;
    }

    private static BufferedImage createImage(int width, int height, Color color) {
        BufferedImage image = new BufferedImage(width, height, BufferedImage.TYPE_INT_RGB);
        Graphics2D graphics = image.createGraphics();
        graphics.setColor(color);
        graphics.fillRect(0, 0, width, height);
        graphics.dispose();
        return image;
    }

    private static BufferedImage createFeatureTarget(int width, int height) {
        BufferedImage image = createImage(width, height, Color.WHITE);
        Graphics2D graphics = image.createGraphics();
        for (int y = 0; y < height; y += 10) {
            for (int x = 0; x < width; x += 10) {
                graphics.setColor(((x + y) / 10) % 2 == 0 ? Color.BLACK : Color.ORANGE);
                graphics.fillRect(x, y, 8, 8);
            }
        }
        graphics.setColor(Color.BLUE);
        graphics.drawString("SHAFT", 28, 44);
        graphics.setColor(Color.RED);
        graphics.fillOval(9, 12, 17, 23);
        graphics.dispose();
        return image;
    }

    private static BufferedImage transparentFeatureTarget(int width, int height, int hiddenRgb) {
        BufferedImage image = new BufferedImage(width, height, BufferedImage.TYPE_INT_ARGB);
        for (int y = 0; y < height; y++) for (int x = 0; x < width; x++) {
            image.setRGB(x, y, hiddenRgb | 0x01000000);
        }
        Graphics2D graphics = image.createGraphics();
        graphics.drawImage(createFeatureTarget(100, 80), 10, 10, null);
        graphics.dispose();
        return image;
    }

    private static BufferedImage rotatedScreenshot(BufferedImage target, double degrees) {
        BufferedImage screenshot = createImage(260, 210, Color.WHITE);
        Graphics2D graphics = screenshot.createGraphics();
        graphics.translate(130, 105);
        graphics.rotate(Math.toRadians(degrees));
        graphics.drawImage(target, -target.getWidth() / 2, -target.getHeight() / 2, null);
        graphics.dispose();
        return screenshot;
    }

    private static BufferedImage createArgbImage(int width, int height, Color color) {
        BufferedImage image = new BufferedImage(width, height, BufferedImage.TYPE_INT_ARGB);
        Graphics2D graphics = image.createGraphics();
        graphics.setColor(color);
        graphics.fillRect(0, 0, width, height);
        graphics.dispose();
        return image;
    }

    private static BufferedImage groupRow(String label) {
        BufferedImage row = createImage(280, 36, Color.WHITE);
        Graphics2D graphics = row.createGraphics();
        try {
            graphics.setColor(Color.WHITE);
            graphics.fillRect(0, 0, 280, 36);
            graphics.setRenderingHint(RenderingHints.KEY_TEXT_ANTIALIASING, RenderingHints.VALUE_TEXT_ANTIALIAS_ON);
            graphics.setColor(Color.BLACK);
            graphics.setFont(new Font(Font.SANS_SERIF, Font.PLAIN, 22));
            graphics.drawString(label, 8, 26);
        } finally {
            graphics.dispose();
        }
        return row;
    }

    private static byte[] encodePng(BufferedImage image) {
        ByteArrayOutputStream output = new ByteArrayOutputStream();
        try {
            ImageIO.write(image, "png", output);
        } catch (Exception e) {
            throw new IllegalStateException(e);
        }
        return output.toByteArray();
    }

    private static class OpenCvBlockingClassLoader extends ClassLoader {
        private static final String TARGET_CLASS = "com.shaft.gui.internal.image.ImageProcessingActions";

        OpenCvBlockingClassLoader(ClassLoader parent) {
            super(parent);
        }

        @Override
        protected Class<?> loadClass(String name, boolean resolve) throws ClassNotFoundException {
            if (name.startsWith("org.opencv") || name.startsWith("nu.pattern")) {
                throw new ClassNotFoundException(name);
            }
            if (TARGET_CLASS.equals(name)) {
                Class<?> loadedClass = findLoadedClass(name);
                if (loadedClass == null) {
                    loadedClass = findClass(name);
                }
                if (resolve) {
                    resolveClass(loadedClass);
                }
                return loadedClass;
            }
            return super.loadClass(name, resolve);
        }

        @Override
        protected Class<?> findClass(String name) throws ClassNotFoundException {
            if (!TARGET_CLASS.equals(name)) {
                return super.findClass(name);
            }
            try (InputStream classBytes = getParent().getResourceAsStream(
                    "com/shaft/gui/internal/image/ImageProcessingActions.class")) {
                if (classBytes == null) {
                    throw new ClassNotFoundException(name);
                }
                byte[] bytes = classBytes.readAllBytes();
                return defineClass(name, bytes, 0, bytes.length);
            } catch (Exception e) {
                throw new ClassNotFoundException(name, e);
            }
        }
    }

}
