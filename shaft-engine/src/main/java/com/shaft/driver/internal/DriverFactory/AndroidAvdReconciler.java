package com.shaft.driver.internal.DriverFactory;

import com.shaft.tools.io.internal.ReportManagerHelper;
import org.apache.logging.log4j.Level;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Optional;

/**
 * Reconciles configured {@code mobile_deviceName} / {@code mobile_avd} names against online
 * {@code adb} emulator serials so local Appium sessions bind an unambiguous {@code appium:udid} (#8368).
 */
final class AndroidAvdReconciler {

    private AndroidAvdReconciler() {
        throw new IllegalStateException("Utility class");
    }

    static List<String> onlineEmulatorSerials(String adbDevicesOutput) {
        if (adbDevicesOutput == null || adbDevicesOutput.isBlank()) {
            return List.of();
        }
        List<String> serials = new ArrayList<>();
        for (String line : adbDevicesOutput.lines().toList()) {
            String trimmed = line.trim();
            if (trimmed.isEmpty() || trimmed.startsWith("List of devices")) {
                continue;
            }
            String[] parts = trimmed.split("\\s+", -1);
            if (parts.length >= 2 && "device".equals(parts[1]) && parts[0].startsWith("emulator-")) {
                serials.add(parts[0]);
            }
        }
        return List.copyOf(serials);
    }

    static Optional<String> reconcileSerial(
            String platformName, String adbDevicesOutput, String requestedAvd, MobilePreflightSupport.CommandRunner runner) {
        if (platformName != null && !platformName.isBlank() && !"android".equalsIgnoreCase(platformName.trim())) {
            return Optional.empty();
        }
        return reconcileSerial(adbDevicesOutput, requestedAvd, runner);
    }

    static Optional<String> reconcileSerial(
            String adbDevicesOutput, String requestedAvd, MobilePreflightSupport.CommandRunner runner) {
        String target = requestedAvd == null ? "" : requestedAvd.trim();
        if (target.isEmpty() || isGenericEmulatorAlias(target)) {
            return Optional.empty();
        }
        List<String> emulators = onlineEmulatorSerials(adbDevicesOutput);
        if (emulators.isEmpty()) {
            return Optional.empty();
        }
        String normalizedTarget = target.replace(' ', '_');
        Map<String, String> bootedAvds = new LinkedHashMap<>();
        for (String serial : emulators) {
            Optional<String> output = runner.run("adb", "-s", serial, "emu", "avd", "name");
            String avdName = parseAvdName(output.orElse(""));
            if (!avdName.isEmpty()) {
                bootedAvds.put(serial, avdName);
                if (avdName.equalsIgnoreCase(target) || avdName.equalsIgnoreCase(normalizedTarget)) {
                    ReportManagerHelper.logDiscrete(
                            "Reconciled mobile_deviceName '" + target + "' to running emulator serial " + serial + ".",
                            Level.INFO);
                    return Optional.of(serial);
                }
            }
        }
        if (!bootedAvds.isEmpty()) {
            throw MobilePreflightSupport.fail("requested AVD '" + target
                    + "' does not match any booted Android emulator (" + formatBootedSummary(bootedAvds)
                    + "). Start the matching AVD or update mobile_deviceName / mobile_udid.");
        }
        return Optional.empty();
    }

    private static boolean isGenericEmulatorAlias(String target) {
        return "ANDROID_EMULATOR".equalsIgnoreCase(target)
                || "Android Emulator".equalsIgnoreCase(target)
                || "emulator".equalsIgnoreCase(target);
    }

    static String parseAvdName(String output) {
        if (output == null || output.isBlank()) {
            return "";
        }
        for (String line : output.lines().toList()) {
            String trimmed = line.trim();
            if (!trimmed.isEmpty() && !"OK".equalsIgnoreCase(trimmed)
                    && !trimmed.toLowerCase(Locale.ROOT).startsWith("error:")) {
                return trimmed;
            }
        }
        return "";
    }

    private static String formatBootedSummary(Map<String, String> bootedAvds) {
        List<String> pairs = new ArrayList<>(bootedAvds.size());
        for (Map.Entry<String, String> entry : bootedAvds.entrySet()) {
            pairs.add(entry.getKey() + "=" + entry.getValue());
        }
        return String.join(", ", pairs);
    }
}
