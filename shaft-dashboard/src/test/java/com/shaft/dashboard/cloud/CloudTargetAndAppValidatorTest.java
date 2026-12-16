package com.shaft.dashboard.cloud;

import com.shaft.dashboard.secrets.SecretsStore;
import com.sun.net.httpserver.HttpServer;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.net.InetSocketAddress;
import java.net.http.HttpClient;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.List;
import java.util.Map;
import java.util.zip.ZipEntry;
import java.util.zip.ZipOutputStream;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class CloudTargetAndAppValidatorTest {

    @Test
    void validatesApkAndIpaBinariesPurelyInJava(@TempDir Path dir) throws Exception {
        // Real APK (AndroidManifest + ARM64)
        Path apk = dir.resolve("app-release.apk");
        writeZip(apk, Map.of(
                "AndroidManifest.xml", "manifest",
                "lib/arm64-v8a/libnative.so", "so"));
        PureJavaAppValidator.AppInspectionResult okApk = PureJavaAppValidator.validate(apk, "android", true);
        assertTrue(okApk.valid());
        assertEquals("android", okApk.detectedOs());
        assertFalse(okApk.emulatorOnlyApk());
        assertEquals(List.of("arm64-v8a"), okApk.abis());

        // Emulator-only x86_64 APK rejected for real-device cloud
        Path x86Apk = dir.resolve("emu-only.apk");
        writeZip(x86Apk, Map.of(
                "AndroidManifest.xml", "manifest",
                "lib/x86_64/libnative.so", "so"));
        PureJavaAppValidator.AppInspectionResult emuCloud = PureJavaAppValidator.validate(x86Apk, "android", true);
        assertFalse(emuCloud.valid());
        assertTrue(emuCloud.emulatorOnlyApk());

        // Valid iPhoneOS IPA
        Path ipa = dir.resolve("Shop.ipa");
        writeZip(ipa, Map.of(
                "Payload/Shop.app/Info.plist", """
                        <plist><dict>
                          <key>CFBundleIdentifier</key><string>com.acme.Shop</string>
                          <key>CFBundleShortVersionString</key><string>2.1.0</string>
                          <key>CFBundleSupportedPlatforms</key><array><string>iPhoneOS</string></array>
                        </dict></plist>
                        """));
        PureJavaAppValidator.AppInspectionResult okIpa = PureJavaAppValidator.validate(ipa, "ios", true);
        assertTrue(okIpa.valid());
        assertEquals("ios", okIpa.detectedOs());
        assertEquals("com.acme.Shop", okIpa.bundleId());

        // Mismatched OS and missing file
        assertFalse(PureJavaAppValidator.validate(ipa, "android", true).valid());
        assertFalse(PureJavaAppValidator.validate(dir.resolve("missing.apk"), "android", false).valid());
        Path badZip = dir.resolve("bad.apk");
        Files.writeString(badZip, "not-a-zip", StandardCharsets.UTF_8);
        assertFalse(PureJavaAppValidator.validate(badZip, "android", false).valid());
    }

    @Test
    void resolvesCloudTargetsWithoutLocalXcodeOrAndroidBlocksAndCachesApps(@TempDir Path repo) throws Exception {
        SecretsStore secrets = new SecretsStore(repo);
        secrets.updateSecrets(Map.of(
                "BROWSERSTACK_USERNAME", "bsuser",
                "BROWSERSTACK_ACCESS_KEY", "bssecretkey",
                "SAUCE_USERNAME", "sauceuser",
                "SAUCE_ACCESS_KEY", "saucesecret",
                "LT_USERNAME", "ltuser",
                "LT_ACCESS_KEY", "ltsecret",
                "SELENIUM_GRID_URL", "http://127.0.0.1:4444/wd/hub"));

        HttpServer mockBs = HttpServer.create(new InetSocketAddress("127.0.0.1", 0), 0);
        mockBs.createContext("/recent_apps.json", ex -> {
            byte[] b = ("["
                    + "{\"app_name\":\"ShopApp.apk\",\"app_version\":\"1.2\",\"app_id\":\"app1\",\"app_url\":\"bs://app1\",\"custom_id\":\"Shop\"},"
                    + "{\"app_name\":\"IosApp\",\"app_version\":\"2.0\",\"app_id\":\"app2\",\"app_url\":\"bs://app2\",\"app_filename\":\"IosApp.ipa\"}"
                    + "]").getBytes(StandardCharsets.UTF_8);
            ex.sendResponseHeaders(200, b.length);
            ex.getResponseBody().write(b);
            ex.close();
        });
        mockBs.start();
        try {
            String bsUrl = "http://127.0.0.1:" + mockBs.getAddress().getPort() + "/recent_apps.json";
            CloudTargetResolver resolver = new CloudTargetResolver(secrets, List.of(
                    new BrowserStackProvider(HttpClient.newHttpClient(), bsUrl),
                    new SauceLabsProvider(),
                    new LambdaTestProvider(),
                    new SeleniumGridProvider()));

            // Cloud iOS target is ready regardless of Linux/Windows host (no local Xcode check!)
            Map<String, Object> iosBs = resolver.resolveTarget("ios", "browserstack");
            assertEquals(true, iosBs.get("ready"));
            assertEquals(true, iosBs.get("cloud"));
            assertEquals(true, resolver.resolveTarget("android", "saucelabs").get("ready"));
            assertEquals(true, resolver.resolveTarget("web", "lambdatest").get("ready"));
            assertEquals(true, resolver.resolveTarget("web", "grid").get("ready"));
            assertEquals(4, resolver.listProviders().size());

            Map<String, Object> apps = resolver.listApps("browserstack", "ios", true);
            assertEquals(1, ((List<?>) apps.get("apps")).size());
            assertThrows(IllegalArgumentException.class, () -> resolver.listApps("unknown", "ios", false));

            // Execution properties & unconfigured fallback branches
            assertFalse(new BrowserStackProvider().buildExecutionProperties(
                    "ios", Map.of("cloudAppUrl", "bs://123", "cloudDevice", "iPhone_16", "cloudOsVersion", "18"), secrets).isEmpty());
            assertFalse(new SauceLabsProvider().buildExecutionProperties("web", Map.of(), secrets).isEmpty());
            assertFalse(new LambdaTestProvider().buildExecutionProperties("web", Map.of(), secrets).isEmpty());
            assertFalse(new SeleniumGridProvider().buildExecutionProperties("web", Map.of(), secrets).isEmpty());

            SecretsStore emptySecrets = new SecretsStore(repo.resolve("empty"));
            assertEquals(false, new SauceLabsProvider().resolveTarget("android", emptySecrets).get("ready"));
            assertEquals(false, new LambdaTestProvider().resolveTarget("android", emptySecrets).get("ready"));
            assertEquals(false, new BrowserStackProvider().resolveTarget("android", emptySecrets).get("ready"));
            assertEquals(true, new CloudTargetResolver(emptySecrets).resolveTarget("web", "local").get("ready"));
        } finally {
            mockBs.stop(0);
        }
    }

    private static void writeZip(Path file, Map<String, String> entries) throws Exception {
        try (ZipOutputStream zos = new ZipOutputStream(Files.newOutputStream(file))) {
            for (var e : entries.entrySet()) {
                zos.putNextEntry(new ZipEntry(e.getKey()));
                zos.write(e.getValue().getBytes(StandardCharsets.UTF_8));
                zos.closeEntry();
            }
        }
    }
}
