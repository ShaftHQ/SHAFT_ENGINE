package com.shaft.tools.io.internal;

import org.apache.logging.log4j.Level;
import org.apache.logging.log4j.Logger;
import org.mockito.ArgumentCaptor;
import org.mockito.Mockito;
import org.testng.Assert;
import org.testng.annotations.Test;

import java.nio.charset.StandardCharsets;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicReference;

/**
 * Unit tests verifying carriage-return ({@code \r}) coalescing in {@link LogRedirector}.
 */
public class LogRedirectorTest {

    @Test(description = "Carriage-return-only frames coalesce in place until newline without flooding Log4j2")
    public void carriageReturnFramesCoalesceUntilNewline() {
        Logger logger = Mockito.mock(Logger.class);
        try (LogRedirector redirector = new LogRedirector(logger, Level.INFO)) {
            redirector.write("frame 1 10%\rframe 2 50%\rframe 3 90%\n".getBytes(StandardCharsets.UTF_8));
        }

        ArgumentCaptor<String> captor = ArgumentCaptor.forClass(String.class);
        Mockito.verify(logger, Mockito.times(1)).log(Mockito.eq(Level.INFO), captor.capture());
        Assert.assertEquals(captor.getValue(), "frame 3 90%");
    }

    @Test(description = "Chunked carriage-return updates do not flush until stream close or newline")
    public void chunkedCarriageReturnUpdatesBufferUntilClose() {
        Logger logger = Mockito.mock(Logger.class);
        LogRedirector redirector = new LogRedirector(logger, Level.WARN);

        redirector.write("step 1\r".getBytes(StandardCharsets.UTF_8));
        redirector.write("step 2\r".getBytes(StandardCharsets.UTF_8));
        for (byte b : "step 3\r".getBytes(StandardCharsets.UTF_8)) {
            redirector.write(b);
        }
        Mockito.verifyNoInteractions(logger);

        redirector.close();
        ArgumentCaptor<String> captor = ArgumentCaptor.forClass(String.class);
        Mockito.verify(logger, Mockito.times(1)).log(Mockito.eq(Level.WARN), captor.capture());
        Assert.assertEquals(captor.getValue(), "step 3");
    }

    @Test(description = "CRLF line endings flush each line cleanly including split write boundaries")
    public void crlfLineEndingsFlushEachLine() {
        Logger logger = Mockito.mock(Logger.class);
        try (LogRedirector redirector = new LogRedirector(logger, Level.INFO)) {
            redirector.write("first\r".getBytes(StandardCharsets.UTF_8));
            redirector.write("\nsecond\r\n".getBytes(StandardCharsets.UTF_8));
        }

        ArgumentCaptor<String> captor = ArgumentCaptor.forClass(String.class);
        Mockito.verify(logger, Mockito.times(2)).log(Mockito.eq(Level.INFO), captor.capture());
        Assert.assertEquals(captor.getAllValues(), List.of("first", "second"));
    }

    @Test(description = "Concurrent threads coalesce carriage-return buffers independently")
    public void concurrentThreadsCoalesceIndependently() throws Exception {
        Logger logger = Mockito.mock(Logger.class);
        LogRedirector redirector = new LogRedirector(logger, Level.INFO);
        CountDownLatch threadOneBuffered = new CountDownLatch(1);
        CountDownLatch threadTwoFlushed = new CountDownLatch(1);
        AtomicReference<Throwable> failure = new AtomicReference<>();

        Thread one = new Thread(() -> {
            try {
                redirector.write("one-initial\r".getBytes(StandardCharsets.UTF_8));
                threadOneBuffered.countDown();
                Assert.assertTrue(threadTwoFlushed.await(5, TimeUnit.SECONDS));
                redirector.write("one-final\n".getBytes(StandardCharsets.UTF_8));
            } catch (Throwable t) {
                failure.compareAndSet(null, t);
            }
        });

        Thread two = new Thread(() -> {
            try {
                Assert.assertTrue(threadOneBuffered.await(5, TimeUnit.SECONDS));
                redirector.write("two-initial\rtwo-final\n".getBytes(StandardCharsets.UTF_8));
                threadTwoFlushed.countDown();
            } catch (Throwable t) {
                failure.compareAndSet(null, t);
                threadTwoFlushed.countDown();
            }
        });

        one.start();
        two.start();
        one.join(5_000);
        two.join(5_000);
        redirector.close();

        Assert.assertNull(failure.get());
        ArgumentCaptor<String> captor = ArgumentCaptor.forClass(String.class);
        Mockito.verify(logger, Mockito.times(2)).log(Mockito.eq(Level.INFO), captor.capture());
        Assert.assertTrue(captor.getAllValues().contains("one-final"));
        Assert.assertTrue(captor.getAllValues().contains("two-final"));
    }
}
