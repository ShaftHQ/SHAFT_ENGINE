package com.shaft.properties.internal;

import org.aeonbits.owner.Config;
import org.aeonbits.owner.Config.LoadPolicy;
import org.aeonbits.owner.Config.Sources;

/**
 * Reads only the Log4j file-appender path, with the same sources, key and default as
 * {@link Log4j#appenderFile_FileName()}.
 *
 * <p>It deliberately does not extend {@link EngineProperties}. OWNER registers a hot-reload task for every
 * config it creates from an {@code @HotReload} type and never cancels it, so the task and the config it
 * holds stay in memory for the life of the JVM. {@link PropertyFileManager#getLogFilePath()} creates a
 * config on every call, and it runs for each retry-diagnostics log line, so a {@link Log4j}-typed lookup
 * leaked two configs per log line after the first retry.
 */
@LoadPolicy(Config.LoadType.MERGE) // same as EngineProperties, which Log4j inherits
@Sources({"system:properties", "file:src/main/resources/properties/log4j2.properties", "file:src/main/resources/properties/default/log4j2.properties", "classpath:log4j2.properties"})
interface LogFilePathConfig extends Config {

    /**
     * File path for the Log4j2 file appender.
     *
     * @return the configured value of {@code appender.file.fileName}
     */
    @Key("appender.file.fileName")
    @DefaultValue("target/logs/log4j.log")
    String fileName();
}
