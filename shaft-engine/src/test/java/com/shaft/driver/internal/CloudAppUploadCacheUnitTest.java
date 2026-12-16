package com.shaft.driver.internal;

import org.testng.Assert;
import org.testng.annotations.AfterMethod;
import org.testng.annotations.BeforeMethod;
import org.testng.annotations.Test;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.attribute.FileTime;
import java.time.Instant;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.Callable;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;

/**
 * Unit tests for {@link CloudAppUploadCache} single-flight deduplication, invalidation, failure eviction, and reset.
 */
public class CloudAppUploadCacheUnitTest {

    private Path tempDir;

    @BeforeMethod(alwaysRun = true)
    public void setUp() throws IOException {
        CloudAppUploadCache.clear();
        tempDir = Files.createTempDirectory("shaft-upload-cache-test");
    }

    @AfterMethod(alwaysRun = true)
    public void tearDown() throws IOException {
        CloudAppUploadCache.clear();
        if (tempDir != null && Files.exists(tempDir)) {
            try (var paths = Files.walk(tempDir)) {
                paths.sorted((a, b) -> b.compareTo(a)).forEach(path -> {
                    try {
                        Files.deleteIfExists(path);
                    } catch (IOException ignored) {
                        // best-effort test cleanup
                    }
                });
            }
        }
    }

    @Test
    public void concurrentThreadsDeduplicateToSingleUploadAndShareResult() throws Exception {
        Path apk = writeApp("app.apk", "apk-v1-bytes");
        int threadCount = 8;
        AtomicInteger uploadCount = new AtomicInteger(0);
        CountDownLatch allArrived = new CountDownLatch(threadCount);
        CountDownLatch startUpload = new CountDownLatch(1);
        CountDownLatch uploadEntered = new CountDownLatch(1);

        ExecutorService pool = Executors.newFixedThreadPool(threadCount);
        try {
            List<Future<CloudAppUploadCache.UploadedApp>> futures = new ArrayList<>();
            for (int i = 0; i < threadCount; i++) {
                final String username = (i % 2 == 0) ? "MohabUser" : "mohabuser";
                Callable<CloudAppUploadCache.UploadedApp> task = () -> {
                    allArrived.countDown();
                    Assert.assertTrue(allArrived.await(5, TimeUnit.SECONDS));
                    return CloudAppUploadCache.getOrUpload(
                            CloudAppUploadCache.Provider.BROWSERSTACK,
                            username,
                            "custom-id",
                            apk,
                            () -> {
                                uploadCount.incrementAndGet();
                                uploadEntered.countDown();
                                try {
                                    Assert.assertTrue(startUpload.await(5, TimeUnit.SECONDS));
                                } catch (InterruptedException e) {
                                    Thread.currentThread().interrupt();
                                    throw new IllegalStateException(e);
                                }
                                return "bs://single-flight-123";
                            });
                };
                futures.add(pool.submit(task));
            }

            Assert.assertTrue(uploadEntered.await(5, TimeUnit.SECONDS));
            startUpload.countDown();

            CloudAppUploadCache.UploadedApp first = futures.getFirst().get(5, TimeUnit.SECONDS);
            Assert.assertEquals(first.appUrl(), "bs://single-flight-123");
            Assert.assertEquals(first.resolvedFileName(), "app.apk");
            Assert.assertFalse(first.sha256().isBlank());
            for (Future<CloudAppUploadCache.UploadedApp> future : futures) {
                Assert.assertEquals(future.get(5, TimeUnit.SECONDS), first);
            }
            Assert.assertEquals(uploadCount.get(), 1);
            Assert.assertEquals(
                    CloudAppUploadCache.findByAppUrl(CloudAppUploadCache.Provider.BROWSERSTACK, "bs://single-flight-123")
                            .orElseThrow(),
                    first);
        } finally {
            pool.shutdownNow();
        }
    }

    @Test
    public void binaryBytesOrMtimeChangeInvalidatesCacheEntry() throws Exception {
        Path apk = writeApp("app.apk", "binary-v1");
        AtomicInteger uploadCount = new AtomicInteger(0);

        CloudAppUploadCache.UploadedApp first = CloudAppUploadCache.getOrUpload(
                CloudAppUploadCache.Provider.LAMBDATEST,
                "user",
                "custom",
                apk,
                () -> "lt://app-" + uploadCount.incrementAndGet());
        CloudAppUploadCache.UploadedApp cached = CloudAppUploadCache.getOrUpload(
                CloudAppUploadCache.Provider.LAMBDATEST,
                "user",
                "custom",
                apk,
                () -> "lt://app-" + uploadCount.incrementAndGet());
        Assert.assertEquals(uploadCount.get(), 1);
        Assert.assertEquals(cached, first);

        // Overwrite with different content and distinct mtime to simulate rebuilt binary.
        Files.writeString(apk, "binary-v2-rebuilt", StandardCharsets.UTF_8);
        Files.setLastModifiedTime(apk, FileTime.from(Instant.now().plusSeconds(10)));

        CloudAppUploadCache.UploadedApp second = CloudAppUploadCache.getOrUpload(
                CloudAppUploadCache.Provider.LAMBDATEST,
                "user",
                "custom",
                apk,
                () -> "lt://app-" + uploadCount.incrementAndGet());
        Assert.assertEquals(uploadCount.get(), 2);
        Assert.assertEquals(second.appUrl(), "lt://app-2");
        Assert.assertNotEquals(second.sha256(), first.sha256());

        // Same size + changed mtime + changed bytes also invalidates.
        Files.writeString(apk, "binary-v3-rebuilt", StandardCharsets.UTF_8);
        Files.setLastModifiedTime(apk, FileTime.from(Instant.now().plusSeconds(20)));
        CloudAppUploadCache.UploadedApp third = CloudAppUploadCache.getOrUpload(
                CloudAppUploadCache.Provider.LAMBDATEST,
                "user",
                "custom",
                apk,
                () -> "lt://app-" + uploadCount.incrementAndGet());
        Assert.assertEquals(uploadCount.get(), 3);
        Assert.assertEquals(third.appUrl(), "lt://app-3");
    }

    @Test
    public void failureEvictsEntryAndAllowsCleanRetry() throws Exception {
        Path ipa = writeApp("app.ipa", "ipa-payload");
        AtomicInteger attempts = new AtomicInteger(0);

        IllegalStateException failure = Assert.expectThrows(IllegalStateException.class, () ->
                CloudAppUploadCache.getOrUpload(
                        CloudAppUploadCache.Provider.BROWSERSTACK,
                        "user",
                        "custom",
                        ipa,
                        () -> {
                            attempts.incrementAndGet();
                            throw new IllegalStateException("upload failed");
                        }));
        Assert.assertEquals(failure.getMessage(), "upload failed");
        Assert.assertEquals(attempts.get(), 1);

        CloudAppUploadCache.UploadedApp retried = CloudAppUploadCache.getOrUpload(
                CloudAppUploadCache.Provider.BROWSERSTACK,
                "user",
                "custom",
                ipa,
                () -> {
                    attempts.incrementAndGet();
                    return "bs://recovered";
                });
        Assert.assertEquals(attempts.get(), 2);
        Assert.assertEquals(retried.appUrl(), "bs://recovered");
    }

    @Test
    public void clearResetsCachedUploadsAndAppUrlLookup() throws Exception {
        Path apk = writeApp("app.apk", "payload");
        AtomicInteger attempts = new AtomicInteger(0);

        CloudAppUploadCache.UploadedApp first = CloudAppUploadCache.getOrUpload(
                CloudAppUploadCache.Provider.BROWSERSTACK,
                "user",
                "custom",
                apk,
                () -> "bs://run-" + attempts.incrementAndGet());
        Assert.assertEquals(first.appUrl(), "bs://run-1");
        Assert.assertTrue(
                CloudAppUploadCache.findByAppUrl(CloudAppUploadCache.Provider.BROWSERSTACK, "bs://run-1").isPresent());

        CloudAppUploadCache.clear();
        Assert.assertTrue(
                CloudAppUploadCache.findByAppUrl(CloudAppUploadCache.Provider.BROWSERSTACK, "bs://run-1").isEmpty());

        CloudAppUploadCache.UploadedApp second = CloudAppUploadCache.getOrUpload(
                CloudAppUploadCache.Provider.BROWSERSTACK,
                "user",
                "custom",
                apk,
                () -> "bs://run-" + attempts.incrementAndGet());
        Assert.assertEquals(attempts.get(), 2);
        Assert.assertEquals(second.appUrl(), "bs://run-2");
    }

    private Path writeApp(String name, String content) throws IOException {
        Path file = tempDir.resolve(name);
        Files.writeString(file, content, StandardCharsets.UTF_8);
        return file;
    }
}
