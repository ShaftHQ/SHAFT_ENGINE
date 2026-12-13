package com.shaft.gui.internal.image;

import com.shaft.gui.image.ImageMatch;
import com.shaft.gui.image.ImageMatchingMode;
import com.shaft.gui.image.ImageTarget;
import org.testng.Assert;
import org.testng.annotations.BeforeClass;
import org.testng.annotations.Test;

import javax.imageio.ImageIO;
import java.awt.Color;
import java.awt.Graphics2D;
import java.awt.image.BufferedImage;
import java.io.ByteArrayOutputStream;
import java.util.List;

public class OpenCvFeatureMatchCharacterizationTest {
    private final OpenCvVisualProcessingProvider provider = new OpenCvVisualProcessingProvider();

    @BeforeClass(alwaysRun = true)
    public void loadOpenCvNativeLibrary() {
        provider.load();
    }

    @Test
    public void featureModeHandlesTransparentAndTexturelessInputsWithoutCrashing() {
        byte[] screenshot = png(120, 120, BufferedImage.TYPE_INT_ARGB, Color.WHITE);
        byte[] transparentRef = png(40, 40, BufferedImage.TYPE_INT_ARGB, new Color(0, 0, 0, 0));

        ImageTarget target = ImageTarget.fromBytes(transparentRef)
                .matchingMode(ImageMatchingMode.FEATURE)
                .minimumConfidence(0.75);
        List<ImageMatch> matches = provider.findImageMatches(target, screenshot);
        Assert.assertTrue(matches.isEmpty());
    }

    @Test
    public void featureModeHandlesComplexCornerPatternInSearchAndTransparentReference() {
        BufferedImage canvas = new BufferedImage(240, 240, BufferedImage.TYPE_INT_ARGB);
        Graphics2D g = canvas.createGraphics();
        g.setColor(Color.WHITE);
        g.fillRect(0, 0, 240, 240);
        g.setColor(Color.BLACK);
        for (int i = 0; i < 6; i++) {
            g.drawRect(60 + i * 7, 60 + i * 7, 90 - i * 14, 90 - i * 14);
            g.fillOval(70 + i * 10, 70 + i * 6, 8, 8);
        }
        g.dispose();

        BufferedImage ref = canvas.getSubimage(55, 55, 100, 100);
        BufferedImage argbRef = new BufferedImage(100, 100, BufferedImage.TYPE_INT_ARGB);
        Graphics2D rg = argbRef.createGraphics();
        rg.drawImage(ref, 0, 0, null);
        rg.dispose();

        ImageTarget target = ImageTarget.fromBytes(encodePng(argbRef))
                .matchingMode(ImageMatchingMode.FEATURE)
                .minimumConfidence(0.70);
        List<ImageMatch> matches = provider.findImageMatches(target, encodePng(canvas));
        Assert.assertFalse(matches.isEmpty());
    }

    private static byte[] png(int width, int height, int type, Color fill) {
        BufferedImage image = new BufferedImage(width, height, type);
        Graphics2D g = image.createGraphics();
        g.setColor(fill);
        g.fillRect(0, 0, width, height);
        g.dispose();
        return encodePng(image);
    }

    private static byte[] encodePng(BufferedImage image) {
        try (ByteArrayOutputStream out = new ByteArrayOutputStream()) {
            ImageIO.write(image, "png", out);
            return out.toByteArray();
        } catch (Exception e) {
            throw new RuntimeException(e);
        }
    }
}
