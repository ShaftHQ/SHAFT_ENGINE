package com.shaft.infrastructure;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.json.JsonMapper;

import java.nio.charset.StandardCharsets;
import java.util.ArrayList;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

/**
 * Appium 3.6.0 pins axios 1.18.1 exactly, so Dependabot security updates for axios
 * are impossible without an npm override (#6358).
 */
class BundledAppiumSecurityOverridesTest {
    private static final JsonMapper JSON = JsonMapper.builder().build();
    private static final Pattern SEMVER = Pattern.compile("([0-9]+)\\.([0-9]+)\\.([0-9]+)");

    @ParameterizedTest
    @ValueSource(strings = {"appium", "appium-ios", "appium-windows"})
    void appiumBundlesOverrideAxiosToThePatchedRelease(String bundle) throws Exception {
        String root = "/com/shaft/infrastructure/" + bundle + "/";
        String manifest = read(root + "package.json");
        String lock = read(root + "package-lock.json").replace("\r\n", "\n");

        JsonNode overrides = JSON.readTree(manifest).path("overrides");
        assertTrue(compareVersions(overrides.path("axios").asText("0.0.0"), "1.20.0") >= 0,
                bundle + " package.json overrides axios");
        JsonNode packages = JSON.readTree(lock).path("packages");
        assertEquals(List.of(), copiesBelowFloor(packages, "axios", "1.20.0"),
                bundle + " lockfile resolves axios below 1.20.0");
        assertTrue(!lock.contains("axios-1.18.1.tgz"), bundle + " lockfile has no vulnerable axios 1.18.1");
    }

    /**
     * npm overrides cannot replace an {@code inBundle} copy or a copy inside a shrinkwrapped
     * driver tree. Those stay on the published driver. Every other copy must resolve at or
     * above its override.
     */
    @ParameterizedTest
    @ValueSource(strings = {"appium", "appium-ios", "appium-windows", "lighthouse", "reporting"})
    void everyCopyOfAnOverriddenPackageResolvesAtOrAboveItsOverride(String bundle) throws Exception {
        String root = "/com/shaft/infrastructure/" + bundle + "/";
        JsonNode overrides = JSON.readTree(read(root + "package.json")).path("overrides");
        JsonNode packages = JSON.readTree(read(root + "package-lock.json")).path("packages");
        List<String> belowOverride = new ArrayList<>();
        for (Map.Entry<String, JsonNode> override : overrides.properties()) {
            for (Map.Entry<String, JsonNode> entry : packages.properties()) {
                if (unreachableByOverride(entry.getKey(), entry.getValue(), packages)) {
                    continue;
                }
                String version = entry.getValue().path("version").asText();
                if (entry.getKey().endsWith("node_modules/" + override.getKey())
                        && compareVersions(version, override.getValue().asText()) < 0) {
                    belowOverride.add(entry.getKey() + "@" + version + " < " + override.getValue().asText());
                }
            }
        }
        assertEquals(List.of(), belowOverride, bundle + " lockfile escapes its npm overrides");
    }

    /**
     * True for a published driver copy that npm overrides do not replace.
     */
    private static boolean unreachableByOverride(String path, JsonNode entry, JsonNode packages) {
        if (entry.path("inBundle").asBoolean(false)) {
            return true;
        }
        String cursor = path;
        while (true) {
            int split = cursor.lastIndexOf("/node_modules/");
            if (split < 0) {
                return false;
            }
            cursor = cursor.substring(0, split);
            if (packages.path(cursor).path("hasShrinkwrap").asBoolean(false)) {
                return true;
            }
        }
    }

    /**
     * Dependabot alerts 270–272: brace-expansion {@code >= 4.0.0, < 5.0.12} in the
     * bundled Appium lock, including copies nested under a driver.
     */
    @ParameterizedTest
    @ValueSource(strings = {"appium", "appium-ios", "appium-windows", "lighthouse", "reporting"})
    void braceExpansionIsOutsideTheVulnerableRange(String bundle) throws Exception {
        JsonNode packages = JSON.readTree(read("/com/shaft/infrastructure/" + bundle + "/package-lock.json"))
                .path("packages");
        List<String> vulnerable = new ArrayList<>();
        for (Map.Entry<String, JsonNode> entry : packages.properties()) {
            if (!entry.getKey().endsWith("node_modules/brace-expansion")) {
                continue;
            }
            String version = entry.getValue().path("version").asText();
            if (compareVersions(version, "4.0.0") >= 0 && compareVersions(version, "5.0.12") < 0) {
                vulnerable.add(entry.getKey() + "@" + version);
            }
        }
        assertEquals(List.of(), vulnerable, bundle + " brace-expansion is in >=4.0.0,<5.0.12");
    }

    /**
     * Dependabot alert 338: proxy-addr before 2.0.8 in the bundled Appium lock,
     * including the copy nested under appium-uiautomator2-driver.
     */
    @Test
    void proxyAddrIsAtLeastThePatchedRelease() throws Exception {
        JsonNode packages = JSON.readTree(read("/com/shaft/infrastructure/appium/package-lock.json")).path("packages");
        List<String> vulnerable = new ArrayList<>();
        for (Map.Entry<String, JsonNode> entry : packages.properties()) {
            if (!entry.getKey().endsWith("node_modules/proxy-addr")) {
                continue;
            }
            String version = entry.getValue().path("version").asText();
            if (compareVersions(version, "2.0.8") < 0) {
                vulnerable.add(entry.getKey() + "@" + version);
            }
        }
        assertEquals(List.of(), vulnerable, "appium proxy-addr is below 2.0.8");
    }

    /**
     * Dependabot alerts #422, #420, #419, #418 (minimatch below 11.0.1) and #414, #411,
     * #408, #405 (glob below 14.0.2). glob 14 depends on minimatch ^11. An {@code inBundle}
     * or shrinkwrapped driver copy stays on the published driver.
     */
    @ParameterizedTest
    @ValueSource(strings = {"appium", "appium-ios", "appium-windows", "reporting"})
    void bundledTreesPinGlobAndMinimatchAboveTheVulnerableFloor(String bundle) throws Exception {
        String root = "/com/shaft/infrastructure/" + bundle + "/";
        JsonNode ov = JSON.readTree(read(root + "package.json")).path("overrides");
        assertTrue(compareVersions(ov.path("minimatch").asText("0.0.0"), "11.0.10") >= 0, bundle + " minimatch override");
        assertTrue(compareVersions(ov.path("glob").asText("0.0.0"), "14.0.6") >= 0, bundle + " glob override");

        JsonNode packages = JSON.readTree(read(root + "package-lock.json")).path("packages");
        List<String> below = copiesBelowFloor(packages, "glob", "14.0.6");
        below.addAll(copiesBelowFloor(packages, "minimatch", "11.0.10"));
        if ("reporting".equals(bundle)) {
            assertTrue(compareVersions(ov.path("dompurify").asText("0.0.0"), "3.5.0") >= 0, "reporting dompurify override");
            below.addAll(copiesBelowFloor(packages, "dompurify", "3.5.0"));
        }
        assertEquals(List.of(), below, bundle + " lockfile leaves advisory package below the floor");
    }

    /**
     * Dependabot alert #407. npm overrides cannot move the {@code inBundle} follow-redirects
     * 1.16.1 copy inside appium-windows-driver. Every other copy must be at least 1.16.2.
     */
    @Test
    void appiumWindowsOverridesFollowRedirectsAndNonBundledCopiesMeetTheFloor() throws Exception {
        JsonNode ov = JSON.readTree(read("/com/shaft/infrastructure/appium-windows/package.json")).path("overrides");
        assertTrue(compareVersions(ov.path("follow-redirects").asText("0.0.0"), "1.16.2") >= 0,
                "appium-windows package.json overrides follow-redirects");
        JsonNode packages = JSON.readTree(read("/com/shaft/infrastructure/appium-windows/package-lock.json"))
                .path("packages");
        assertEquals(List.of(), copiesBelowFloor(packages, "follow-redirects", "1.16.2"),
                "appium-windows follow-redirects below 1.16.2");
    }

    private static List<String> copiesBelowFloor(JsonNode packages, String name, String floor) {
        List<String> below = new ArrayList<>();
        for (Map.Entry<String, JsonNode> entry : packages.properties()) {
            if (unreachableByOverride(entry.getKey(), entry.getValue(), packages)) {
                continue;
            }
            if (!entry.getKey().endsWith("node_modules/" + name)) {
                continue;
            }
            String version = entry.getValue().path("version").asText();
            if (compareVersions(version, floor) < 0) {
                below.add(entry.getKey() + "@" + version + " < " + floor);
            }
        }
        return below;
    }

    private static int compareVersions(String left, String right) {
        Matcher a = SEMVER.matcher(left);
        Matcher b = SEMVER.matcher(right);
        assertTrue(a.lookingAt() && b.lookingAt(), "not semver: " + left + " / " + right);
        for (int group = 1; group <= 3; group++) {
            int difference = compareDigits(a.group(group), b.group(group));
            if (difference != 0) {
                return difference;
            }
        }
        return 0;
    }

    private static int compareDigits(String left, String right) {
        String a = left.replaceFirst("^0+(?=.)", "");
        String b = right.replaceFirst("^0+(?=.)", "");
        return a.length() != b.length() ? Integer.compare(a.length(), b.length()) : a.compareTo(b);
    }

    private static String read(String resource) throws Exception {
        try (var input = BundledAppiumSecurityOverridesTest.class.getResourceAsStream(resource)) {
            return new String(Objects.requireNonNull(input, resource).readAllBytes(), StandardCharsets.UTF_8);
        }
    }
}
