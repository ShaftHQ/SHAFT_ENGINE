package com.shaft.infrastructure;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class AndroidAvdMetadataTest {

    @Test
    void healTargetZeroRepairsDottedMinorAndIntegerApiFromConfigIni(@TempDir Path avdHome) throws Exception {
        Path dottedAvd = Files.createDirectories(avdHome.resolve("Pixel_36_1.avd"));
        Files.writeString(dottedAvd.resolve("config.ini"),
                "image.sysdir.1=system-images/android-36.1/google_apis/x86_64/\nhw.ramSize=4096\n");
        Path dottedIni = avdHome.resolve("Pixel_36_1.ini");
        Files.writeString(dottedIni,
                "path=" + dottedAvd + "\npath.rel=avd/Pixel_36_1.avd\ntarget=android-0\n");

        AndroidAvdMetadata.AvdTargetHealResult dottedResult =
                AndroidAvdMetadata.healTargetZero(avdHome, "Pixel_36_1");
        assertTrue(dottedResult.healed());
        assertEquals("android-36.1", dottedResult.resolvedTarget());
        assertTrue(Files.readString(dottedIni).contains("target=android-36.1"));
        assertFalse(Files.readString(dottedIni).contains("target=android-0"));

        Path intAvd = Files.createDirectories(avdHome.resolve("Pixel_36.avd"));
        Files.writeString(intAvd.resolve("config.ini"),
                "image.sysdir.1=system-images\\android-36\\google_apis\\x86_64\\\n");
        Path intIni = avdHome.resolve("Pixel_36.ini");
        Files.writeString(intIni, "target=android-0\n");

        AndroidAvdMetadata.AvdTargetHealResult intResult =
                AndroidAvdMetadata.healTargetZero(avdHome, "Pixel_36");
        assertTrue(intResult.healed());
        assertEquals("android-36", intResult.resolvedTarget());
        assertEquals("target=android-36\n", Files.readString(intIni));
    }

    @Test
    void healTargetZeroLeavesValidMissingSysdirAndSerialsUntouched(@TempDir Path avdHome) throws Exception {
        Path validAvd = Files.createDirectories(avdHome.resolve("Valid_AVD.avd"));
        Files.writeString(validAvd.resolve("config.ini"), "image.sysdir.1=system-images/android-36/google_apis/x86_64/\n");
        Path validIni = avdHome.resolve("Valid_AVD.ini");
        String validContent = "path=" + validAvd + "\ntarget=android-36\n";
        Files.writeString(validIni, validContent);

        AndroidAvdMetadata.AvdTargetHealResult validResult =
                AndroidAvdMetadata.healTargetZero(avdHome, "Valid_AVD");
        assertFalse(validResult.healed());
        assertEquals(validContent, Files.readString(validIni));

        Path noSysdirAvd = Files.createDirectories(avdHome.resolve("NoSysdir.avd"));
        Files.writeString(noSysdirAvd.resolve("config.ini"), "hw.ramSize=2048\n");
        Path noSysdirIni = avdHome.resolve("NoSysdir.ini");
        Files.writeString(noSysdirIni, "target=android-0\n");

        AndroidAvdMetadata.AvdTargetHealResult missingResult =
                AndroidAvdMetadata.healTargetZero(avdHome, "NoSysdir");
        assertFalse(missingResult.healed());
        assertTrue(missingResult.warning().contains("image.sysdir.1"));
        assertEquals("target=android-0\n", Files.readString(noSysdirIni));

        assertFalse(AndroidAvdMetadata.healTargetZero(avdHome, "emulator-5554").healed());
        assertFalse(AndroidAvdMetadata.healTargetZero(avdHome, "../escape").healed());
        assertFalse(AndroidAvdMetadata.healTargetZero(avdHome, "").healed());
    }

    @Test
    void healTargetZeroRejectsSymlinkedIniPaths(@TempDir Path temp) throws Exception {
        Path avdHome = Files.createDirectories(temp.resolve("avd"));
        Path realIni = temp.resolve("real.ini");
        Files.writeString(realIni, "target=android-0\n");
        Path linkIni = avdHome.resolve("Linked.ini");
        try {
            Files.createSymbolicLink(linkIni, realIni);
        } catch (UnsupportedOperationException | IOException unsupported) {
            org.junit.jupiter.api.Assumptions.abort("Symlinks unavailable: " + unsupported.getMessage());
        }
        assertThrows(IOException.class, () -> AndroidAvdMetadata.healTargetZero(avdHome, "Linked"));
    }

    @Test
    void tuneAvdConfigSetsKeyboardAndFloorsWithoutShrinkingLargerValues(@TempDir Path temp) throws Exception {
        Path smallConfig = temp.resolve("small-config.ini");
        Files.writeString(smallConfig, "hw.keyboard=no\nhw.ramSize=2048\ndisk.dataPartition.size=2048M\n");

        AndroidAvdMetadata.tuneAvdConfig(smallConfig, 4096, 6144);
        String tunedSmall = Files.readString(smallConfig);
        assertTrue(tunedSmall.contains("hw.keyboard=yes"));
        assertTrue(tunedSmall.contains("hw.ramSize=4096"));
        assertTrue(tunedSmall.contains("disk.dataPartition.size=6144M"));

        Path largeConfig = temp.resolve("large-config.ini");
        Files.writeString(largeConfig, "hw.ramSize=8192\ndisk.dataPartition.size=8192M\n");

        AndroidAvdMetadata.tuneAvdConfig(largeConfig, 4096, 6144);
        String tunedLarge = Files.readString(largeConfig);
        assertTrue(tunedLarge.contains("hw.keyboard=yes"));
        assertTrue(tunedLarge.contains("hw.ramSize=8192"));
        assertTrue(tunedLarge.contains("disk.dataPartition.size=8192M"));

        Path gigConfig = temp.resolve("gig-config.ini");
        Files.writeString(gigConfig, "disk.dataPartition.size=8G\n");
        AndroidAvdMetadata.tuneAvdConfig(gigConfig, 4096, 6144);
        assertTrue(Files.readString(gigConfig).contains("disk.dataPartition.size=8G"));
    }

    @Test
    void highDpiOrLargeRamAvdDetectsTierConditions(@TempDir Path avdHome) throws Exception {
        Path compactAvd = Files.createDirectories(avdHome.resolve("Compact.avd"));
        Files.writeString(compactAvd.resolve("config.ini"),
                "hw.ramSize=2048\nhw.lcd.width=1080\nhw.lcd.height=2340\nhw.lcd.density=420\n");
        assertFalse(AndroidAvdMetadata.isHighDpiOrLargeRamAvd(avdHome, "Compact", 2048));

        Path highDpiAvd = Files.createDirectories(avdHome.resolve("Pixel9Pro.avd"));
        Files.writeString(highDpiAvd.resolve("config.ini"),
                "hw.ramSize=2048\nhw.lcd.width=1344\nhw.lcd.height=2992\nhw.lcd.density=480\n");
        assertTrue(AndroidAvdMetadata.isHighDpiOrLargeRamAvd(avdHome, "Pixel9Pro", 2048));
        assertTrue(AndroidAvdMetadata.isHighDpiOrLargeRamAvd(avdHome, "Compact", 3072));
    }
}
