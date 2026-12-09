package com.shaft.heal.model;

/**
 * Supported element evidence platforms.
 */
public enum HealingPlatform {
    WEB,
    ANDROID,
    IOS,
    NATIVE,
    DESKTOP,
    UNKNOWN;

    /**
     * Returns whether the platform uses a native accessibility tree.
     *
     * @return {@code true} for native mobile/desktop platforms
     */
    public boolean nativePlatform() {
        return this == ANDROID || this == IOS || this == NATIVE || this == DESKTOP;
    }
}
