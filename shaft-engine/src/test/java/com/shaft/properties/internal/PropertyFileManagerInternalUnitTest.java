package com.shaft.properties.internal;

import org.aeonbits.owner.Config;
import org.aeonbits.owner.ConfigFactory;
import org.testng.Assert;
import org.testng.annotations.AfterMethod;
import org.testng.annotations.Test;

import java.lang.reflect.Field;
import java.util.ArrayDeque;
import java.util.Deque;
import java.util.concurrent.ScheduledExecutorService;
import java.util.concurrent.ScheduledThreadPoolExecutor;

public class PropertyFileManagerInternalUnitTest {
    @Test(description = "Log4j config path normalization should preserve jar resource URLs")
    public void normalizeLog4jConfigPathPreservesJarResourceUrl() {
        String jarResourcePath = "jar:file:/C:/test/shaft-engine.jar!/resources/properties/default/log4j2.properties";

        Assert.assertEquals(PropertyFileManager.normalizeLog4jConfigPath(jarResourcePath), jarResourcePath);
        var resolved = PropertyFileManager.resolveJarArchiveUrl("jar:file:/C:/Program Files/s.jar!/resources/");
        Assert.assertTrue(resolved.isPresent());
        Assert.assertEquals(resolved.get().getProtocol(), "file");
        Assert.assertTrue(PropertyFileManager.resolveJarArchiveUrl("/tmp/no-bang.jar").isEmpty());
    }

    @Test(description = "Literal capabilities. and browserStack. prefix slicing avoids regex wildcard splits")
    public void literalPrefixSlicingPreservesNestedKeysAndSkipsNonDotMatches() {
        ThreadLocalPropertiesManager.setProperty("capabilities.capabilities.nested", "v1");
        ThreadLocalPropertiesManager.setProperty("capabilitiesXbad", "ignored");
        ThreadLocalPropertiesManager.setProperty("browserStack.sdk.browserStack.flag", "v2");
        ThreadLocalPropertiesManager.setProperty("browserStackXbad", "ignored");
        Assert.assertEquals(PropertyFileManager.getCustomWebDriverDesiredCapabilities().getCapability("capabilities.nested"), "v1");
        Assert.assertNull(PropertyFileManager.getCustomWebDriverDesiredCapabilities().getCapability("bad"));
        Assert.assertEquals(PropertyFileManager.getCustomBrowserstackCapabilities().get("sdk.browserStack.flag"), "v2");
        Assert.assertFalse(PropertyFileManager.getCustomBrowserstackCapabilities().containsKey("bad"));
    }

    @AfterMethod(alwaysRun = true)
    public void tearDown() {
        ThreadLocalPropertiesManager.clear();
    }

    @Test(description = "Issue #6824: typed language and locale setters feed the Appium capability map")
    public void typedLanguageAndLocaleSettersReachTheAppiumCapabilities() {
        com.shaft.driver.SHAFT.Properties.mobile.set().language("ar").locale("EG");

        var capabilities = PropertyFileManager.getAppiumDesiredCapabilities();

        Assert.assertEquals(capabilities.get("mobile_language"), "ar");
        Assert.assertEquals(capabilities.get("mobile_locale"), "EG");
        Assert.assertEquals(com.shaft.driver.SHAFT.Properties.mobile.language(), "ar");
        Assert.assertEquals(com.shaft.driver.SHAFT.Properties.mobile.locale(), "EG");
    }

    @Test(description = "A Windows-style absolute mobile_app path must be left unchanged regardless of the host OS running the JVM")
    public void getAppiumDesiredCapabilitiesLeavesWindowsAbsolutePathUnchanged() {
        ThreadLocalPropertiesManager.setProperty("mobile_app", "C:\\Windows\\System32\\notepad.exe");

        var capabilities = PropertyFileManager.getAppiumDesiredCapabilities();

        Assert.assertEquals(capabilities.get("mobile_app"), "C:\\Windows\\System32\\notepad.exe");
    }

    @Test(description = "A Unix-style absolute mobile_app path must be left unchanged regardless of the host OS running the JVM")
    public void getAppiumDesiredCapabilitiesLeavesUnixAbsolutePathUnchanged() {
        ThreadLocalPropertiesManager.setProperty("mobile_app", "/opt/apps/foo.apk");

        var capabilities = PropertyFileManager.getAppiumDesiredCapabilities();

        Assert.assertEquals(capabilities.get("mobile_app"), "/opt/apps/foo.apk");
    }

    @Test(description = "A genuinely relative mobile_app path is still resolved against user.dir")
    public void getAppiumDesiredCapabilitiesResolvesRelativePathAgainstUserDir() {
        ThreadLocalPropertiesManager.setProperty("mobile_app", "apps/foo.apk");

        var capabilities = PropertyFileManager.getAppiumDesiredCapabilities();

        String expected = new java.io.File(System.getProperty("user.dir"), "apps/foo.apk").getAbsolutePath();
        Assert.assertEquals(capabilities.get("mobile_app"), expected);
    }

    @Test(description = "Issue #6385: bundled defaults and custom.properties template resolve to existing locations")
    public void bundledDefaultsAndTemplateResolve() {
        String defaults = PropertyFileManager.resolveBundledDefaultPropertiesFolderPath();
        Assert.assertFalse(defaults.isBlank());
        String template = PropertyFileManager.resolveCustomPropertiesTemplatePath();
        Assert.assertTrue(template.endsWith("custom.properties"), template);
        Assert.assertTrue(template.startsWith("jar:") || new java.io.File(template).isFile(), template);
        String log4j = PropertyFileManager.getLog4jConfigPath();
        Assert.assertTrue(log4j.contains("log4j2.properties"), log4j);
    }

    @Test(description = "Issue #8225: the log-path lookup runs on every retry-diagnostics log line, so its config type must not be hot-reloaded (OWNER never cancels hot-reload tasks)")
    public void logFilePathConfigIsNotAHotReloadType() {
        Assert.assertTrue(hasHotReload(Log4j.class),
                "Control: Log4j inherits @HotReload from EngineProperties, so a Log4j lookup per call registers a task each time.");
        Assert.assertFalse(hasHotReload(LogFilePathConfig.class),
                "LogFilePathConfig must not carry @HotReload itself or through any super-interface.");
    }

    @Test(description = "Issue #8225: the log-path lookup reads the same sources, key and default as Log4j.appenderFile_FileName")
    public void logFilePathConfigReadsTheSameSettingAsLog4j() throws NoSuchMethodException {
        Assert.assertEquals(LogFilePathConfig.class.getAnnotation(Config.Sources.class).value(),
                Log4j.class.getAnnotation(Config.Sources.class).value());
        // Log4j inherits its load policy (MERGE) from EngineProperties; OWNER's default would be FIRST.
        Assert.assertEquals(LogFilePathConfig.class.getAnnotation(Config.LoadPolicy.class).value(),
                EngineProperties.class.getAnnotation(Config.LoadPolicy.class).value());
        var lookup = LogFilePathConfig.class.getMethod("fileName");
        var log4j = Log4j.class.getMethod("appenderFile_FileName");
        Assert.assertEquals(lookup.getAnnotation(Config.Key.class).value(), log4j.getAnnotation(Config.Key.class).value());
        Assert.assertEquals(lookup.getAnnotation(Config.DefaultValue.class).value(),
                log4j.getAnnotation(Config.DefaultValue.class).value());
    }

    @Test(description = "Issue #8225: the log-path lookup resolves the same value as Log4j.appenderFile_FileName, including from the properties files")
    public void logFilePathConfigResolvesTheSameValueAsLog4j() {
        // With no system property set, the value must come from the same properties files that Log4j merges.
        String key = "appender.file.fileName";
        String saved = System.getProperty(key);
        System.clearProperty(key);
        try {
            Assert.assertEquals(ConfigFactory.create(LogFilePathConfig.class).fileName(),
                    ConfigFactory.create(Log4j.class).appenderFile_FileName());
        } finally {
            if (saved != null) {
                System.setProperty(key, saved);
            }
        }
    }

    @Test(description = "Issue #8225: repeated getLogFilePath calls must not leave OWNER hot-reload tasks behind")
    @SuppressWarnings("PMD.AvoidAccessibilityAlteration") // OWNER exposes no task count; the test swaps its private scheduler.
    public void getLogFilePathDoesNotScheduleAHotReloadTaskPerCall() throws ReflectiveOperationException {
        // OWNER keeps one hot-reload task (and the config it reloads) per config created from a @HotReload type,
        // on the scheduler of its shared factory. Swap in a scheduler we can count, then put the original back.
        Field instanceField = ConfigFactory.class.getDeclaredField("INSTANCE");
        instanceField.setAccessible(true); // NOPMD - test-only OWNER scheduler inspection
        Object factory = instanceField.get(null);
        Field schedulerField = factory.getClass().getDeclaredField("scheduler");
        schedulerField.setAccessible(true); // NOPMD - test-only OWNER scheduler inspection
        ScheduledExecutorService original = (ScheduledExecutorService) schedulerField.get(factory);
        ScheduledThreadPoolExecutor counting = new ScheduledThreadPoolExecutor(1);
        int calls = 200;
        try {
            schedulerField.set(factory, counting);
            for (int i = 0; i < calls; i++) {
                PropertyFileManager.getLogFilePath();
            }
            // Before the fix every call added one task (200). A small allowance covers configs other tests may create meanwhile.
            Assert.assertTrue(counting.getQueue().size() < calls / 4,
                    "getLogFilePath left " + counting.getQueue().size() + " hot-reload tasks after " + calls + " calls.");
        } finally {
            schedulerField.set(factory, original);
            counting.shutdownNow();
        }
    }

    @Test(description = "JAR archive URL resolution handles non-jar, plain path, and invalid URLs safely")
    public void resolveJarArchiveUrlHandlesEdgeInputs() {
        Assert.assertTrue(PropertyFileManager.resolveJarArchiveUrl(null).isEmpty());
        Assert.assertTrue(PropertyFileManager.resolveJarArchiveUrl("plain/dir").isEmpty());
        Assert.assertTrue(PropertyFileManager.resolveJarArchiveUrl("archive.txt!/entry").isEmpty());
        Assert.assertTrue(PropertyFileManager.resolveJarArchiveUrl("local.jar!/resources/").isPresent());
        Assert.assertTrue(PropertyFileManager.resolveJarArchiveUrl("jar:file:///bad[url].jar!/resources/").isEmpty());
    }

    @Test(description = "#8375: external JAR default properties extract to target/resources/properties/default unless overridden")
    public void defaultPropertiesFolderPathDefaultsIntoTargetDirectory() {
        String previous = System.getProperty(PropertiesHelper.BOOTSTRAP_DIRECTORY_PROPERTY);
        try {
            System.clearProperty(PropertiesHelper.BOOTSTRAP_DIRECTORY_PROPERTY);
            Assert.assertEquals(PropertiesHelper.defaultPropertiesFolderPath(), "target/resources/properties/default");
            Assert.assertTrue(PropertyFileManager.getLog4jConfigPath().endsWith("log4j2.properties"));

            System.setProperty(PropertiesHelper.BOOTSTRAP_DIRECTORY_PROPERTY, "target/custom-bootstrap");
            Assert.assertEquals(PropertiesHelper.defaultPropertiesFolderPath(), "target/custom-bootstrap/default");
        } finally {
            if (previous == null) {
                System.clearProperty(PropertiesHelper.BOOTSTRAP_DIRECTORY_PROPERTY);
            } else {
                System.setProperty(PropertiesHelper.BOOTSTRAP_DIRECTORY_PROPERTY, previous);
            }
        }
    }

    /** Walks the type and all its super-interfaces, as OWNER's PropertiesManager looks up {@code @HotReload}. */
    private static boolean hasHotReload(Class<?> type) {
        Deque<Class<?>> pending = new ArrayDeque<>();
        pending.push(type);
        while (!pending.isEmpty()) {
            Class<?> current = pending.pop();
            if (current.getAnnotation(Config.HotReload.class) != null) {
                return true;
            }
            for (Class<?> parent : current.getInterfaces()) {
                pending.push(parent);
            }
        }
        return false;
    }
}
