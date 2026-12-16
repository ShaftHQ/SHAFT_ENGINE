package com.shaft.dashboard.cloud;

import com.shaft.dashboard.secrets.SecretsStore;

import java.util.List;
import java.util.Map;

/**
 * SPI for cloud device/browser execution providers ({@code browserstack}, {@code saucelabs},
 * {@code lambdatest}, {@code grid}).
 */
public interface CloudProvider {

    /**
     * Stable lowercase provider identifier (e.g. {@code browserstack}).
     *
     * @return provider ID
     */
    String id();

    /**
     * Human-readable provider display name.
     *
     * @return display name
     */
    String displayName();

    /**
     * Checks whether credentials or endpoint configuration exist in {@link SecretsStore} or environment.
     *
     * @param secrets secrets store
     * @return {@code true} when configured
     */
    boolean isConfigured(SecretsStore secrets);

    /**
     * Resolves target readiness and preflight diagnostics for {@code platform} without false local OS blocks.
     *
     * @param platform normalized platform ({@code web}, {@code api}, {@code android}, {@code ios}, {@code desktop})
     * @param secrets  secrets store
     * @return target resolution map
     */
    Map<String, Object> resolveTarget(String platform, SecretsStore secrets);

    /**
     * Lists uploaded app builds for {@code os} ({@code android} or {@code ios}).
     *
     * @param os      target mobile OS
     * @param refresh whether to bypass in-memory cache
     * @param secrets secrets store
     * @return list of app build metadata maps (masked credentials)
     */
    List<Map<String, Object>> listApps(String os, boolean refresh, SecretsStore secrets);

    /**
     * Builds CLI {@code -Dprop=val} execution properties for this provider.
     *
     * @param platform normalized platform
     * @param params   run request parameters
     * @param secrets  secrets store
     * @return validated CLI property arguments
     */
    List<String> buildExecutionProperties(String platform, Map<String, Object> params, SecretsStore secrets);
}
