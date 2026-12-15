package com.shaft.gui.internal.image;

import com.shaft.gui.image.ImageMatch;
import com.shaft.gui.image.ImageMatchingMode;
import com.shaft.gui.image.ImageTarget;
import com.shaft.tools.io.internal.CheckpointStatus;
import io.qameta.allure.model.Status;
import com.google.common.hash.Hashing;
import com.shaft.tools.internal.support.InternalCliBridge;
import com.shaft.tools.internal.support.JavaHelper;
import com.shaft.tools.io.ReportManager;
import com.shaft.tools.io.internal.FailureReporter;
import com.shaft.tools.io.internal.ReportManagerHelper;
import org.apache.logging.log4j.Level;
import org.openqa.selenium.By;
import org.openqa.selenium.Platform;
import org.openqa.selenium.WebDriver;
import org.openqa.selenium.remote.Browser;

import javax.annotation.Nullable;
import javax.imageio.ImageIO;
import java.awt.*;
import java.awt.image.BufferedImage;
import java.awt.image.DataBuffer;
import java.io.ByteArrayOutputStream;
import java.io.File;
import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.util.*;
import java.util.List;
import java.util.Optional;
import java.util.concurrent.ConcurrentHashMap;

@SuppressWarnings("SpellCheckingInspection")
public class ImageProcessingActions {
    private static final String DIRECTORY_PROCESSING = "/processingDirectory/";
    private static final String DIRECTORY_FAILED = "/failedImagesDirectory/";
    private static final int HIGHLIGHT_OUTLINE_THICKNESS = 5;
    private static final ThreadLocal<String> aiFolderPath = ThreadLocal.withInitial(() -> "");

    private ImageProcessingActions() {
        throw new IllegalStateException("Utility class");
    }

    public static void compareImageFolders(String referenceFolderPath, String testFolderPath, double threshold) {
        try {
            File referenceFolder = new File(referenceFolderPath);
            File testFolder = new File(testFolderPath);

            // cleaning legacy processing folders and previous failures
            InternalCliBridge.files().deleteFolder(referenceFolder.getAbsolutePath() + DIRECTORY_PROCESSING);
            InternalCliBridge.files().deleteFolder(testFolder.getAbsolutePath() + DIRECTORY_PROCESSING);
            InternalCliBridge.files().deleteFolder(testFolder.getAbsolutePath() + DIRECTORY_FAILED);

            // preparing objects for files
            File[] referenceFiles = referenceFolder.listFiles();
            File[] testFiles = testFolder.listFiles();

            ReportManager.log("Comparing \"" + Objects.requireNonNull(testFiles).length + "\" image files from the testFolder \""
                    + testFolder.getPath() + "\" against \"" + Objects.requireNonNull(referenceFiles).length
                    + "\" image files from the referenceFolder \"" + referenceFolder.getPath() + "\".");

            // sorting objects for files by fileName
            Arrays.sort(referenceFiles);
            Arrays.sort(testFiles);

            // confirming that the number of screenshots match
            if (referenceFiles.length == testFiles.length) {
                // compare images from the test directory against the reference directory
                compareImageFolders(referenceFiles, testFiles, testFolder, threshold);

            } else {
                // fail because the number of screenshots don't match
                // referenceFiles.length == testFiles.length
                final String message = "Number of screenshots  [" + testFiles.length + "] from the test folder [" + testFolderPath
                        + "] do not match the number of screenshots [" + referenceFiles.length
                        + "] from the reference folder [" + referenceFolderPath + "].";
                FailureReporter.fail(message);
            }

        } catch (NullPointerException | IOException e) {
            FailureReporter.fail(ImageProcessingActions.class, "Failed to compare image files ...", e);
        }
    }

    public static byte[] highlightElementInScreenshot(byte[] targetScreenshot,
                                                      org.openqa.selenium.Rectangle elementLocation, Color highlightColor) {
        return highlightElementInScreenshot(targetScreenshot, elementLocation, highlightColor, null);
    }

    /**
     * Highlights {@code elementLocation} on {@code targetScreenshot}, scaling coordinates dynamically
     * from {@code logicalWindowSize} to the PNG pixel dimensions so Retina {@code @2x}/{@code @3x}
     * mobile screenshots align accurately (#8336).
     */
    public static byte[] highlightElementInScreenshot(byte[] targetScreenshot,
                                                      org.openqa.selenium.Rectangle elementLocation, Color highlightColor,
                                                      @Nullable org.openqa.selenium.Dimension logicalWindowSize) {
        BufferedImage image = decodeOpaqueScreenshot(targetScreenshot);
        if (image == null) {
            return targetScreenshot == null ? new byte[0] : targetScreenshot;
        }
        double[] rect = resolveHighlightRect(image, elementLocation, logicalWindowSize);
        drawHighlightRect(image, rect, highlightColor);

        ByteArrayOutputStream output = new ByteArrayOutputStream();
        try {
            ImageIO.write(image, "jpg", output);
        } catch (IOException e) {
            ReportManagerHelper.logDiscrete(e);
        }
        return output.toByteArray();
    }

    @Nullable
    private static BufferedImage decodeOpaqueScreenshot(@Nullable byte[] targetScreenshot) {
        if (targetScreenshot == null) {
            return null;
        }
        BufferedImage image;
        try (var input = new java.io.ByteArrayInputStream(targetScreenshot)) {
            image = ImageIO.read(input);
        } catch (IOException e) {
            // Best-effort highlight: undecodable bytes (common with Mockito stub screenshots)
            // must not abort the surrounding failure-evidence path.
            return null;
        }
        if (image == null || !image.getColorModel().hasAlpha()) {
            return image;
        }
        // JPEG cannot encode alpha channels; flatten native PNG alpha onto an opaque RGB raster.
        BufferedImage opaqueImage = new BufferedImage(image.getWidth(), image.getHeight(), BufferedImage.TYPE_INT_RGB);
        Graphics2D flatten = opaqueImage.createGraphics();
        try {
            flatten.drawImage(image, 0, 0, null);
        } finally {
            flatten.dispose();
        }
        return opaqueImage;
    }

    private static double[] resolveHighlightRect(BufferedImage image,
                                                 org.openqa.selenium.Rectangle elementLocation,
                                                 @Nullable org.openqa.selenium.Dimension logicalWindowSize) {
        double elementHeight = elementLocation.getHeight();
        double elementWidth = elementLocation.getWidth();
        double xPos = elementLocation.getX();
        double yPos = elementLocation.getY();
        String platform = com.shaft.properties.internal.Properties.platform.targetPlatform();

        if (logicalWindowSize != null && logicalWindowSize.getWidth() > 0 && logicalWindowSize.getHeight() > 0) {
            double scaleX = (double) image.getWidth() / logicalWindowSize.getWidth();
            double scaleY = (double) image.getHeight() / logicalWindowSize.getHeight();
            if (scaleY > scaleX * 1.1) {
                scaleY = scaleX;
            }
            elementWidth *= scaleX;
            xPos *= scaleX;
            elementHeight *= scaleY;
            yPos *= scaleY;
        } else {
            double scale = resolveFallbackHighlightScale(platform);
            elementHeight *= scale;
            elementWidth *= scale;
            xPos *= scale;
            yPos *= scale;
        }
        yPos += resolveHighlightYOffset(platform, elementHeight);
        return new double[]{xPos, yPos, elementWidth, elementHeight};
    }

    private static double resolveFallbackHighlightScale(String platform) {
        if (platform.equalsIgnoreCase(Platform.IOS.name())
                || platform.equalsIgnoreCase(Platform.MAC.name())
                || (platform.equalsIgnoreCase(Platform.LINUX.name())
                && com.shaft.properties.internal.Properties.visuals.screenshotParamsScalingFactor() != 1)) {
            return 2.0;
        }
        if (platform.equalsIgnoreCase(Platform.WINDOWS.name())) {
            return com.shaft.properties.internal.Properties.visuals.screenshotParamsScalingFactor();
        }
        return 1.0;
    }

    private static double resolveHighlightYOffset(String platform, double elementHeight) {
        if (platform.equalsIgnoreCase(Platform.IOS.name())
                && com.shaft.properties.internal.Properties.mobile.browserName().equalsIgnoreCase(Browser.SAFARI.browserName())) {
            return elementHeight + 2 * HIGHLIGHT_OUTLINE_THICKNESS;
        }
        if ((platform.equalsIgnoreCase(Platform.ANDROID.name())
                && com.shaft.properties.internal.Properties.mobile.appPackage().equalsIgnoreCase("com.android.chrome"))
                || platform.equalsIgnoreCase(Platform.MAC.name())) {
            return 2 * HIGHLIGHT_OUTLINE_THICKNESS;
        }
        return 0.0;
    }

    private static void drawHighlightRect(BufferedImage image, double[] rect, Color highlightColor) {
        Graphics2D graphics = image.createGraphics();
        try {
            graphics.setColor(highlightColor);
            graphics.setStroke(new BasicStroke(HIGHLIGHT_OUTLINE_THICKNESS));
            graphics.drawRect((int) Math.round(rect[0] - HIGHLIGHT_OUTLINE_THICKNESS),
                    (int) Math.round(rect[1] - HIGHLIGHT_OUTLINE_THICKNESS),
                    (int) Math.round(rect[2] + 2 * HIGHLIGHT_OUTLINE_THICKNESS),
                    (int) Math.round(rect[3] + 2 * HIGHLIGHT_OUTLINE_THICKNESS));
        } finally {
            graphics.dispose();
        }
    }

    public static List<Integer> findImageWithinCurrentPage(String referenceImagePath, byte[] currentPageScreenshot) {
        return VisualProcessingProviderRegistry.requireProvider()
                .findImageWithinCurrentPage(referenceImagePath, currentPageScreenshot);
    }

    /**
     * Resolves a typed target in a screenshot. An unspecified occurrence requires a unique match so repeated
     * controls cannot be clicked nondeterministically.
     *
     * @return the selected match, or empty when no requested occurrence is present
     * @throws IllegalStateException when an occurrence is not specified and more than one match is present
     */
    public static Optional<ImageMatch> findImageWithinCurrentPage(ImageTarget target, byte[] currentPageScreenshot) {
        Objects.requireNonNull(target, "Image target cannot be null.");
        if (currentPageScreenshot == null || currentPageScreenshot.length == 0) {
            return Optional.empty();
        }
        List<ImageMatch> matches = listImageMatches(target, currentPageScreenshot);
        if (target.occurrence().isPresent()) {
            int occurrence = target.occurrence().getAsInt();
            return occurrence < matches.size() ? Optional.of(matches.get(occurrence)) : Optional.empty();
        }
        if (matches.size() > 1) {
            throw new IllegalStateException("Image target is ambiguous: " + matches.size()
                    + " matches met the confidence threshold. Select an occurrence or narrow the search region.");
        }
        return matches.stream().findFirst();
    }

    /**
     * True when at least one match is present. Repeated identical controls are visible, not absent.
     * Presence uses match count, never exception text.
     */
    public static boolean isImageTargetPresent(ImageTarget target, byte[] currentPageScreenshot) {
        List<ImageMatch> matches = listImageMatches(target, currentPageScreenshot);
        if (target.occurrence().isPresent()) {
            return target.occurrence().getAsInt() < matches.size();
        }
        return !matches.isEmpty();
    }

    /**
     * Swipe-into-view needs a unique match. Any-match presence would stop on lookalike tabs.
     */
    public static boolean isUniqueImageTargetInView(ImageTarget target, byte[] currentPageScreenshot) {
        if (target.occurrence().isPresent()) {
            List<ImageMatch> matches = listImageMatches(target, currentPageScreenshot);
            return target.occurrence().getAsInt() < matches.size();
        }
        if (target.matchingMode() == ImageMatchingMode.AUTO) {
            return hasDiscriminatingUniqueTemplate(target, currentPageScreenshot);
        }
        List<ImageMatch> matches = listImageMatches(target, currentPageScreenshot);
        if (matches.size() == 1) {
            return true;
        }
        if (!matches.isEmpty()) {
            return false;
        }
        if (target.matchingMode() == ImageMatchingMode.FEATURE) {
            return hasDiscriminatingUniqueTemplate(target, currentPageScreenshot);
        }
        return false;
    }

    private static boolean hasDiscriminatingUniqueTemplate(ImageTarget target, byte[] currentPageScreenshot) {
        double reportedThreshold = target.minimumConfidence().orElseGet(
                () -> com.shaft.properties.internal.Properties.visuals.visualMatchingThreshold());
        double uniqueFloor = Math.max(reportedThreshold, 0.98);
        List<ImageMatch> ranked = listImageMatches(
                target.matchingMode(ImageMatchingMode.TEMPLATE).minimumConfidence(uniqueFloor),
                currentPageScreenshot);
        return ranked.size() == 1;
    }

    private static boolean hasUniqueMatch(ImageTarget target, byte[] currentPageScreenshot) {
        List<ImageMatch> matches = listImageMatches(target, currentPageScreenshot);
        if (target.occurrence().isPresent()) {
            return target.occurrence().getAsInt() < matches.size();
        }
        return matches.size() == 1;
    }

    private static List<ImageMatch> listImageMatches(ImageTarget target, byte[] currentPageScreenshot) {
        Objects.requireNonNull(target, "Image target cannot be null.");
        if (currentPageScreenshot == null || currentPageScreenshot.length == 0) {
            return List.of();
        }
        return VisualProcessingProviderRegistry.requireProvider()
                .findImageMatches(target, currentPageScreenshot);
    }

    private static final ConcurrentHashMap<String, String> locatorHashMapping = new ConcurrentHashMap<>();

    /**
     * Formats a Selenium locator into the stable visual-baseline file-name hash used by SHAFT.
     *
     * @param elementLocator locator of the element being compared
     * @return stable hashed baseline file name without extension
     */
    public static String formatElementLocatorToImagePath(By elementLocator) {
        return formatElementLocatorToImagePath(JavaHelper.formatLocatorToString(elementLocator), String.valueOf(elementLocator));
    }

    /**
     * Formats a backend-neutral locator description into the stable visual-baseline file-name hash used by SHAFT.
     *
     * @param elementLocatorName stable element locator description
     * @return stable hashed baseline file name without extension
     */
    public static String formatElementLocatorToImagePath(String elementLocatorName) {
        return formatElementLocatorToImagePath(Objects.requireNonNull(elementLocatorName, "elementLocatorName"), elementLocatorName);
    }

    private static String formatElementLocatorToImagePath(String locatorKey, String locatorLogText) {
        String elementFileName = ReportManagerHelper.getCallingClassFullName() + "_" + locatorKey;
        return locatorHashMapping.computeIfAbsent(elementFileName, key -> {
            String hashedFileName = key.replaceAll("[\\[\\]\\'\\/:]", "").replaceAll("[\\W\\s]", "_").replaceAll("_{2}", "_")
                    .replaceAll("_{2}", "_").replaceAll("contains", "_contains").replaceAll("_$", "");
            // https://github.com/ShaftHQ/SHAFT_ENGINE/issues/1604
            hashedFileName = Hashing.sha256().hashString(key, StandardCharsets.UTF_8).toString();
            ReportManager.logDiscrete("Element Locator \"" + locatorLogText + "\" was formatted to \"" + key + "\".", Level.DEBUG);
            return hashedFileName;
        });
    }

    /**
     * Reads the existing reference image for a Selenium locator, when present.
     *
     * @param elementLocator locator of the element being compared
     * @return encoded reference image bytes, or {@code null} when no baseline exists
     */
    public static byte[] getReferenceImage(By elementLocator) {
        String hashedLocatorName = ImageProcessingActions.formatElementLocatorToImagePath(elementLocator);
        return getReferenceImageByHashedLocatorName(hashedLocatorName);
    }

    /**
     * Reads the existing reference image for a backend-neutral locator, when present.
     *
     * @param elementLocatorName stable element locator description
     * @return encoded reference image bytes, or {@code null} when no baseline exists
     */
    public static byte[] getReferenceImage(String elementLocatorName) {
        String hashedLocatorName = ImageProcessingActions.formatElementLocatorToImagePath(elementLocatorName);
        return getReferenceImageByHashedLocatorName(hashedLocatorName);
    }

    @Nullable
    private static byte[] getReferenceImageByHashedLocatorName(String hashedLocatorName) {
        String referenceImagePath = resolveExistingBaselinePath(hashedLocatorName, false);
        if (InternalCliBridge.files().doesFileExist(referenceImagePath)) {
            return InternalCliBridge.files().readFileAsByteArray(referenceImagePath);
        } else {
            return null;
        }
    }

    public static byte[] getShutterbugDifferencesImage(By elementLocator) {
        String hashedLocatorName = ImageProcessingActions.formatElementLocatorToImagePath(elementLocator);
        return getShutterbugDifferencesImageByHashedLocatorName(hashedLocatorName);
    }

    /**
     * Reads a generated Shutterbug differences image for a backend-neutral locator, when present.
     *
     * @param elementLocatorName stable element locator description
     * @return encoded differences image bytes, or an empty byte array when no differences image exists
     */
    public static byte[] getShutterbugDifferencesImage(String elementLocatorName) {
        String hashedLocatorName = ImageProcessingActions.formatElementLocatorToImagePath(elementLocatorName);
        return getShutterbugDifferencesImageByHashedLocatorName(hashedLocatorName);
    }

    private static byte[] getShutterbugDifferencesImageByHashedLocatorName(String hashedLocatorName) {
        String referenceImagePath = getAiFolderPath() + hashedLocatorName + "_shutterbug.png";
        if (InternalCliBridge.files().doesFileExist(referenceImagePath)) {
            return InternalCliBridge.files().readFileAsByteArray(referenceImagePath);
        } else {
            return new byte[0];
        }
    }

    public static Boolean compareAgainstBaseline(WebDriver driver, By elementLocator, byte[] elementScreenshot, VisualValidationEngine visualValidationEngine) {
        String hashedLocatorName = ImageProcessingActions.formatElementLocatorToImagePath(elementLocator);
        String resolvedPng = resolveBaselineWithRootFallback(hashedLocatorName + ".png");
        String visualBaselinePath = resolvedPng.endsWith(".png")
                ? resolvedPng.substring(0, resolvedPng.length() - 4)
                : getAiFolderPath() + hashedLocatorName;
        return VisualProcessingProviderRegistry.requireProvider().compareAgainstBaseline(
                driver, elementLocator, elementScreenshot, visualValidationEngine,
                visualBaselinePath + ".png", visualBaselinePath + "_shutterbug");
    }

    /**
     * Compares backend-neutral screenshot bytes against the visual baseline for the supplied locator description.
     *
     * @param elementLocatorName stable element locator description
     * @param elementScreenshot encoded screenshot bytes
     * @param visualValidationEngine requested visual validation engine
     * @return {@code true} when the comparison passes or creates a new baseline
     */
    public static Boolean compareAgainstBaseline(String elementLocatorName, byte[] elementScreenshot, VisualValidationEngine visualValidationEngine) {
        String hashedLocatorName = ImageProcessingActions.formatElementLocatorToImagePath(elementLocatorName);
        String resolvedPng = resolveBaselineWithRootFallback(hashedLocatorName + ".png");
        String visualBaselinePath = resolvedPng.endsWith(".png")
                ? resolvedPng.substring(0, resolvedPng.length() - 4)
                : getAiFolderPath() + hashedLocatorName;
        return VisualProcessingProviderRegistry.requireProvider().compareAgainstBaseline(
                elementLocatorName, elementScreenshot, visualValidationEngine,
                visualBaselinePath + ".png", visualBaselinePath + "_shutterbug");
    }

    private static String resolveBaselineWithRootFallback(String fileName) {
        String primaryPath = getAiFolderPath() + fileName;
        if (InternalCliBridge.files().doesFileExist(primaryPath)) {
            return primaryPath;
        }
        return ScreenshotHelper.resolveBaselineReadPath(getAiFolderPath(), fileName);
    }

    /**
     * Compares an element's actual screenshot against its visual-regression baseline using a pixel-level diff.
     * Saves the actual screenshot as the new baseline when none exists yet, or when {@code -Dshaft.updateSnapshots=true}.
     *
     * @param elementLocator locator of the element being compared
     * @param actualScreenshot encoded screenshot bytes of the current state
     * @param maskRects pixel-space {@code [x, y, width, height]} regions to exclude from comparison, or {@code null}
     * @param maxDiffPixels maximum allowed differing pixel count, or {@code null} to ignore this budget
     * @param maxDiffPixelRatio maximum allowed differing pixel ratio (0.0-1.0), or {@code null} to ignore this budget
     * @return the comparison result
     */
    public static VisualProcessingProvider.ScreenshotComparisonResult compareScreenshotAgainstBaseline(
            By elementLocator, byte[] actualScreenshot, List<int[]> maskRects, Integer maxDiffPixels, Double maxDiffPixelRatio) {
        return compareScreenshotAgainstBaselineByHash(formatElementLocatorToImagePath(elementLocator), actualScreenshot, maskRects, maxDiffPixels, maxDiffPixelRatio);
    }

    /**
     * Compares a backend-neutral actual screenshot (e.g. a full-page capture) against its visual-regression
     * baseline using a pixel-level diff. Saves the actual screenshot as the new baseline when none exists yet,
     * or when {@code -Dshaft.updateSnapshots=true}.
     *
     * @param baselineKey stable backend-neutral baseline description
     * @param actualScreenshot encoded screenshot bytes of the current state
     * @param maskRects pixel-space {@code [x, y, width, height]} regions to exclude from comparison, or {@code null}
     * @param maxDiffPixels maximum allowed differing pixel count, or {@code null} to ignore this budget
     * @param maxDiffPixelRatio maximum allowed differing pixel ratio (0.0-1.0), or {@code null} to ignore this budget
     * @return the comparison result
     */
    public static VisualProcessingProvider.ScreenshotComparisonResult compareScreenshotAgainstBaseline(
            String baselineKey, byte[] actualScreenshot, List<int[]> maskRects, Integer maxDiffPixels, Double maxDiffPixelRatio) {
        return compareScreenshotAgainstBaselineByHash(formatElementLocatorToImagePath(baselineKey), actualScreenshot, maskRects, maxDiffPixels, maxDiffPixelRatio);
    }

    private static VisualProcessingProvider.ScreenshotComparisonResult compareScreenshotAgainstBaselineByHash(
            String hashedName, byte[] actualScreenshot, List<int[]> maskRects, Integer maxDiffPixels, Double maxDiffPixelRatio) {
        String artifactPrefix = getAiFolderPath() + hashedName + browserPlatformSuffix();
        String newBaselineImagePath = artifactPrefix + ".png";
        String actualImagePath = artifactPrefix + "_actual.png";
        String diffImagePath = artifactPrefix + "_diff.png";
        boolean updateSnapshots = com.shaft.properties.internal.Properties.visuals.updateSnapshots();
        String baselineImagePath = resolveExistingBaselinePath(hashedName, true);

        if (!InternalCliBridge.files().doesFileExist(baselineImagePath) || updateSnapshots) {
            ReportManager.logDiscrete("Passing the test and saving a reference screenshot baseline.");
            InternalCliBridge.files().writeToFile(newBaselineImagePath, actualScreenshot);
            deleteBaselineArtifactIfPresent(actualImagePath);
            deleteBaselineArtifactIfPresent(diffImagePath);
            return new VisualProcessingProvider.ScreenshotComparisonResult(true, new byte[0], 0, 0.0);
        }

        byte[] baselineImage = InternalCliBridge.files().readFileAsByteArray(baselineImagePath);
        VisualProcessingProvider.ScreenshotComparisonResult result = VisualProcessingProviderRegistry.requireProvider()
                .compareScreenshotAgainstBaseline(baselineImage, actualScreenshot, maskRects, maxDiffPixels, maxDiffPixelRatio);

        if (!result.matched()) {
            if (actualScreenshot != null && actualScreenshot.length > 0) {
                InternalCliBridge.files().writeToFile(actualImagePath, actualScreenshot);
            } else {
                deleteBaselineArtifactIfPresent(actualImagePath);
            }
            if (result.diffImage() != null && result.diffImage().length > 0) {
                InternalCliBridge.files().writeToFile(diffImagePath, result.diffImage());
            } else {
                deleteBaselineArtifactIfPresent(diffImagePath);
            }
        } else {
            deleteBaselineArtifactIfPresent(actualImagePath);
            deleteBaselineArtifactIfPresent(diffImagePath);
        }
        return result;
    }

    private static void deleteBaselineArtifactIfPresent(String path) {
        var fileActions = InternalCliBridge.files();
        if (fileActions.doesFileExist(path)) {
            fileActions.deleteFile(path);
        }
    }

    /**
     * Resolves the on-disk path of an existing {@code matchesScreenshot} baseline for the given hashed name,
     * preferring the per-browser/OS naming scheme and falling back to the legacy (pre-per-browser/OS) baseline
     * when only that one exists. When neither exists, returns the new-scheme path so callers create baselines there.
     *
     * @param hashedName    stable hashed baseline file name without extension or browser/OS suffix
     * @param logFallback   whether to emit a one-line notice when falling back to a legacy baseline
     * @return the resolved baseline path to read from (or to treat as "missing" when creating a new baseline)
     */
    private static String resolveExistingBaselinePath(String hashedName, boolean logFallback) {
        String newFileName = hashedName + browserPlatformSuffix() + ".png";
        String legacyFileName = hashedName + ".png";
        String newBaselineImagePath = getAiFolderPath() + newFileName;
        if (InternalCliBridge.files().doesFileExist(newBaselineImagePath)) {
            return newBaselineImagePath;
        }
        String legacyBaselineImagePath = getAiFolderPath() + legacyFileName;
        if (InternalCliBridge.files().doesFileExist(legacyBaselineImagePath)) {
            if (logFallback) {
                ReportManager.logDiscrete("No per-browser/OS baseline found at \"" + newBaselineImagePath
                        + "\"; falling back to legacy baseline \"" + legacyBaselineImagePath + "\".");
            }
            return legacyBaselineImagePath;
        }
        String rootOsNewPath = ScreenshotHelper.resolveBaselineReadPath(getAiFolderPath(), newFileName);
        if (!rootOsNewPath.equals(newBaselineImagePath)) {
            return rootOsNewPath;
        }
        String rootOsLegacyPath = ScreenshotHelper.resolveBaselineReadPath(getAiFolderPath(), legacyFileName);
        if (!rootOsLegacyPath.equals(legacyBaselineImagePath)) {
            return rootOsLegacyPath;
        }
        return newBaselineImagePath;
    }

    /**
     * Builds the sanitized {@code _<browser>_<platform>} suffix appended to {@code matchesScreenshot} baseline
     * file names so that cross-browser/OS runs no longer share (and fight over) a single baseline image.
     *
     * @return the sanitized browser/platform suffix, e.g. {@code "_chrome_windows"}
     */
    private static String browserPlatformSuffix() {
        String browser = sanitizeForBaselineFileName(com.shaft.properties.internal.Properties.web.targetBrowserName());
        String platform = sanitizeForBaselineFileName(com.shaft.properties.internal.Properties.platform.targetPlatform());
        return "_" + browser + "_" + platform;
    }

    /**
     * Lowercases and strips non-alphanumeric characters so browser/platform names are safe to embed in file names.
     *
     * @param value raw browser or platform name
     * @return sanitized, file-system-safe value (possibly empty)
     */
    private static String sanitizeForBaselineFileName(String value) {
        if (value == null) {
            return "";
        }
        return value.toLowerCase(Locale.ROOT).replaceAll("[^a-z0-9]", "");
    }

    private static void compareImageFolders(File[] referenceFiles, File[] testFiles, File testFolder, double threshold) throws IOException {
        int passedImagesCount = 0;
        int failedImagesCount = 0;

        // compare images from the test directory against the reference directory
        for (int index = 0; index < testFiles.length; index++) {
            File testFile = testFiles[index];
            File referenceFile = referenceFiles[index];
            float percentage = 0;
            // take buffer data from both image files //

            BufferedImage biA = ImageIO.read(testFile);
            DataBuffer dbA = biA.getData().getDataBuffer();
            float sizeA = dbA.getSize();

            BufferedImage biB = ImageIO.read(referenceFile);
            DataBuffer dbB = biB.getData().getDataBuffer();
            float sizeB = dbB.getSize();
            float count = 0;

            // compare data-buffer objects //
            if (sizeA == sizeB) {

                for (int i = 0; i < sizeA; i++) {

                    if (dbA.getElem(i) == dbB.getElem(i)) {
                        count = count + 1;
                    }

                }
                percentage = (count * 100) / sizeA;
            } else {
                ReportManager.log("Both the images are not of same size");
            }

            String relatedReferenceFileName = referenceFile.getName();
            String relatedTestFileName = testFile.getName();

            try (InputStream refIn = Files.newInputStream(referenceFile.toPath());
                 InputStream testIn = Files.newInputStream(testFile.toPath())) {
                List<Object> referenceScreenshotAttachment = Arrays.asList(
                        "Reference Screenshot", relatedReferenceFileName, refIn);
                List<Object> testScreenshotAttachment = Arrays.asList(
                        "Test Screenshot", relatedTestFileName, testIn);
                ReportManagerHelper.log(
                        "Test Screenshot \"" + relatedTestFileName + "\" and related Reference Image \""
                                + relatedReferenceFileName + "\" match by \"" + percentage + "\" percent.",
                        Arrays.asList(referenceScreenshotAttachment, testScreenshotAttachment),
                        percentage >= threshold ? CheckpointStatus.PASS : CheckpointStatus.FAIL);
            } catch (IOException ioEx) {
                ReportManagerHelper.logDiscrete(ioEx);
                continue;
            }

            if (percentage >= threshold) {
                passedImagesCount++;
            } else {
                // copying image to failed images directory
                InternalCliBridge.files().copyFile(testFile.getAbsolutePath(),
                        testFolder.getAbsolutePath() + DIRECTORY_FAILED + relatedTestFileName + "_testImage");
                InternalCliBridge.files().copyFile(referenceFile.getAbsolutePath(),
                        testFolder.getAbsolutePath() + DIRECTORY_FAILED + relatedTestFileName + "_referenceImage");
                failedImagesCount++;
            }
        }

        ReportManager.log("\"" + passedImagesCount + "\" images passed, and \"" + failedImagesCount
                        + "\" images failed the threshold of \"" + threshold + "%\" matching.",
                failedImagesCount > 0 ? Status.FAILED : Status.PASSED);
        if (failedImagesCount > 0) {
            FailureReporter.failAssertion("\"" + failedImagesCount + "\" images failed the threshold of \""
                    + threshold + "%\" matching.");
        }

    }

    public static void loadOpenCV() {
        VisualProcessingProviderRegistry.requireProvider().load();
    }

    /**
     * Loads the optional visual processing provider when it is available.
     * Engine startup uses this method so installations that do not include
     * {@code shaft-visual} remain quiet until a visual operation is requested.
     */
    public static void loadOpenCVIfAvailable() {
        VisualProcessingProviderRegistry.findProvider().ifPresent(VisualProcessingProvider::load);
    }

    private static String getAiFolderPath() {
        String currentAiFolderPath = aiFolderPath.get();
        if (currentAiFolderPath == null || currentAiFolderPath.isEmpty()) {
            currentAiFolderPath = ScreenshotHelper.getAiAidedElementIdentificationFolderPath();
            aiFolderPath.set(currentAiFolderPath);
        }
        return currentAiFolderPath;
    }

    /** Clears the thread-local AI element identification folder cache. */
    public static void clearAiFolderPath() {
        aiFolderPath.remove();
    }

    @SuppressWarnings("unused")
    public enum VisualValidationEngine {
        EXACT_SHUTTERBUG,
        EXACT_OPENCV,
        EXACT_EYES,
        STRICT_EYES,
        CONTENT_EYES,
        LAYOUT_EYES
    }
}
