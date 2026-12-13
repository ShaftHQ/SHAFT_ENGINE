package com.shaft.tools.internal.support;

import com.shaft.infrastructure.SetupOptions;
import com.shaft.infrastructure.SetupProfile;
import com.shaft.infrastructure.ShaftCachePaths;
import com.shaft.properties.internal.Infrastructure;
import com.shaft.properties.internal.Properties;

import java.net.URI;
import java.nio.file.Path;
import java.time.Duration;

/**
 * Resolves {@link SetupOptions} from the active {@code infrastructure.*} and {@code platform.*}
 * properties without depending on the {@code com.shaft.driver.SHAFT} facade.
 */
public final class InfrastructureOptions {
    private InfrastructureOptions() {
        throw new IllegalStateException("Utility class");
    }

    /**
     * Builds setup options from the current {@code infrastructure.*} properties.
     *
     * @return resolved {@link SetupOptions}
     */
    public static SetupOptions current() {
        Infrastructure configured = Properties.infrastructure;
        ShaftCachePaths paths = configured.cacheDirectory().isBlank()
                ? ShaftCachePaths.current()
                : cachePaths(Path.of(configured.cacheDirectory()));
        SetupOptions options = SetupOptions.defaults(configured.profile(), paths)
                .withMode(configured.mode())
                .withOffline(configured.offline())
                .withAutoStart(configured.autoStart())
                .withPreferSystemTools(configured.preferSystemTools())
                .withReuseOwnedProcesses(configured.reuseOwnedProcesses())
                .withTimeouts(duration("infrastructure.startupTimeout", configured.startupTimeout()),
                        duration("infrastructure.shutdownTimeout", configured.shutdownTimeout()));
        String executionAddress = Properties.platform.executionAddress();
        if (usesExecutionEndpoint(configured.profile()) && executionAddress != null
                && !executionAddress.isBlank() && !executionAddress.equalsIgnoreCase("local")
                && !executionAddress.equalsIgnoreCase("dockerized")) {
            String normalized = executionAddress.matches("(?i)^https?://.*")
                    ? executionAddress
                    : "http://" + executionAddress;
            options = options.withRemoteEndpoint(URI.create(normalized));
        }
        return options;
    }

    private static boolean usesExecutionEndpoint(SetupProfile profile) {
        return switch (profile) {
            case WEB_LOCAL, SELENIUM_GRID, MOBILE_ANDROID, MOBILE_IOS, MOBILE_WINDOWS, HEALENIUM -> true;
            default -> false;
        };
    }

    private static Duration duration(String property, String value) {
        try {
            Duration duration = Duration.parse(value);
            if (duration.isZero() || duration.isNegative()) {
                throw new IllegalArgumentException();
            }
            return duration;
        } catch (RuntimeException invalid) {
            throw new IllegalArgumentException(property + " must be a positive ISO-8601 duration.", invalid);
        }
    }

    private static ShaftCachePaths cachePaths(Path configured) {
        Path cache = configured.normalize();
        if (!cache.isAbsolute()) {
            throw new IllegalArgumentException("infrastructure.cacheDirectory must be absolute.");
        }
        Path data = cache.resolve("data");
        return new ShaftCachePaths(cache, data, cache.resolve("downloads"),
                data.resolve("tools"), data.resolve("state"), data.resolve("receipts"));
    }
}
