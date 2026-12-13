package com.shaft.tools.io.internal;

import java.lang.reflect.Method;

/**
 * Runner-neutral test execution metadata view read by reporting and trace writers without
 * depending on {@code com.shaft.listeners.*}.
 */
public interface ExecutionMetadata {
    /**
     * Stable runner identifier used for deduplicated counting.
     *
     * @return stable test identifier
     */
    String stableId();

    /**
     * Test class name.
     *
     * @return class name
     */
    String className();

    /**
     * Test method name.
     *
     * @return method name
     */
    String methodName();

    /**
     * Runner display name.
     *
     * @return display name
     */
    String displayName();

    /**
     * Runner or annotation description.
     *
     * @return description
     */
    String description();

    /**
     * Reflected Java test method when available.
     *
     * @return Java method or {@code null}
     */
    Method method();

    /**
     * Execution throwable when the test did not pass.
     *
     * @return throwable or {@code null}
     */
    Throwable throwable();

    /**
     * Whether this result belongs to a retried invocation.
     *
     * @return {@code true} if retried
     */
    boolean retried();
}
