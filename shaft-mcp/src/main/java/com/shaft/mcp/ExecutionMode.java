package com.shaft.mcp;

/**
 * Execution display mode across browser, mobile emulator/simulator, and desktop surfaces.
 */
public enum ExecutionMode {
    /** Launches visible GUI windows (Chrome/Edge UI, Android Emulator window, iOS Simulator.app, OS desktop). */
    HEADED,
    /** Launches without display windows (-headless, Android -no-window, simctl boot, Xvfb virtual display). */
    HEADLESS
}
