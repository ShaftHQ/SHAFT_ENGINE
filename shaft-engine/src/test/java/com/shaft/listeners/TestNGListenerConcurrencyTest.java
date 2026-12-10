package com.shaft.listeners;

import com.shaft.test.unittests.TestNGListenerDryRunUnitTest;
import org.mockito.Mockito;
import org.testng.ITestListener;
import org.testng.ITestNGMethod;
import org.testng.TestRunner;
import org.testng.annotations.Test;
import org.testng.internal.RuntimeBehavior;

import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.Executors;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.TimeoutException;
import java.util.concurrent.atomic.AtomicInteger;

import static org.testng.Assert.assertEquals;
import static org.testng.Assert.assertFalse;
import static org.testng.Assert.assertThrows;
import static org.testng.Assert.assertTrue;

/**
 * Verifies concurrent {@link TestNGListener#onStart(org.testng.ITestContext)} calls serialize
 * leaked dry-run recovery and initialize engine/suite state strictly once.
 */
@Test(singleThreaded = true)
public class TestNGListenerConcurrencyTest {
    private static final String DRY_RUN = RuntimeBehavior.TESTNG_MODE_DRYRUN;

    @Test
    public void parallelOnStartSerializesInitializationAfterLeakedDryRun() throws Exception {
        String previous = System.getProperty(DRY_RUN);
        try {
            System.setProperty(DRY_RUN, "true");
            AtomicInteger setupCalls = new AtomicInteger();
            AtomicInteger preflightCalls = new AtomicInteger();
            CountDownLatch enteredSetup = new CountDownLatch(1);
            CountDownLatch releaseSetup = new CountDownLatch(1);

            TestNGListener listener = new TestNGListener(
                    () -> {
                        setupCalls.incrementAndGet();
                        enteredSetup.countDown();
                        try {
                            assertTrue(releaseSetup.await(5, TimeUnit.SECONDS));
                        } catch (InterruptedException interrupted) {
                            Thread.currentThread().interrupt();
                            throw new IllegalStateException(interrupted);
                        }
                    },
                    preflightCalls::incrementAndGet);

            listener.onExecutionStart();

            ITestListener exec1 = TestNGListenerDryRunUnitTest.newExecutionListenerPublic();
            ITestListener exec2 = TestNGListenerDryRunUnitTest.newExecutionListenerPublic();
            ITestListener exec3 = TestNGListenerDryRunUnitTest.newExecutionListenerPublic();
            TestRunner c1 = runnerWith(List.of(exec1));
            TestRunner c2 = runnerWith(List.of(exec2));
            TestRunner c3 = runnerWith(List.of(exec3));

            try (var pool = Executors.newFixedThreadPool(2)) {
                var f1 = pool.submit(() -> {
                    listener.onStart(c1);
                    return Boolean.TRUE;
                });
                assertTrue(enteredSetup.await(5, TimeUnit.SECONDS));
                var f2 = pool.submit(() -> {
                    listener.onStart(c2);
                    return Boolean.TRUE;
                });
                // Second caller must block until first caller finishes setup & preflight and publishes engineStarted.
                assertThrows(TimeoutException.class, () -> f2.get(80, TimeUnit.MILLISECONDS));
                assertEquals(setupCalls.get(), 1);
                assertEquals(preflightCalls.get(), 0);

                releaseSetup.countDown();
                assertTrue(f1.get(5, TimeUnit.SECONDS));
                assertTrue(f2.get(5, TimeUnit.SECONDS));
            }

            listener.onStart(c3);
            assertFalse(RuntimeBehavior.isDryRun());
            assertEquals(setupCalls.get(), 1);
            assertEquals(preflightCalls.get(), 1);
        } finally {
            if (previous == null) {
                System.clearProperty(DRY_RUN);
            } else {
                System.setProperty(DRY_RUN, previous);
            }
        }
    }

    private static TestRunner runnerWith(List<ITestListener> listeners) {
        TestRunner runner = Mockito.mock(TestRunner.class);
        Mockito.when(runner.getTestListeners()).thenReturn(listeners);
        Mockito.when(runner.getAllTestMethods()).thenReturn(new ITestNGMethod[0]);
        return runner;
    }
}
