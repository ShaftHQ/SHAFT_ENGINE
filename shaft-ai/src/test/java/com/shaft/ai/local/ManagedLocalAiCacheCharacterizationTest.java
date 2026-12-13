package com.shaft.ai.local;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.List;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

class ManagedLocalAiCacheCharacterizationTest {
    @TempDir
    Path temp;

    @Test
    void rejectsMalformedOrOverlappingOwnerManifestEntries() throws Exception {
        String zeroDigest = "0".repeat(64);
        List<String> invalidManifests = List.of(
                """
                {"schemaVersion":2,"installations":[]}""",
                """
                {"schemaVersion":1,"installations":[
                  {"id":"a","rootPath":"runtime/a","files":[{"path":"runtime/a/f","size":1,"sha256":"%s"}]},
                  {"id":"b","rootPath":"runtime/a/sub","files":[{"path":"runtime/a/sub/g","size":1,"sha256":"%s"}]}
                ]}""".formatted(zeroDigest, zeroDigest),
                """
                {"schemaVersion":1,"installations":[
                  {"id":"a","rootPath":"runtime/a","files":[
                    {"path":"runtime/a/f","size":1,"sha256":"%s"},
                    {"path":"runtime/a/f","size":1,"sha256":"%s"}
                  ]}
                ]}""".formatted(zeroDigest, zeroDigest),
                """
                {"schemaVersion":1,"installations":[
                  {"id":"a","rootPath":"runtime/a","files":[{"path":"runtime/b/f","size":1,"sha256":"%s"}]}
                ]}""".formatted(zeroDigest),
                """
                {"schemaVersion":1,"installations":[
                  {"id":"a","rootPath":"runtime/a","files":[{"path":"runtime/a/f","size":1,"sha256":"not-hex"}]}
                ]}""",
                """
                {"schemaVersion":1,"installations":[
                  {"id":"a","rootPath":"runtime/a","files":[]}
                ]}"""
        );
        for (int i = 0; i < invalidManifests.size(); i++) {
            Path cache = temp.resolve("case-" + i);
            Files.createDirectories(cache);
            Files.writeString(cache.resolve("owner-manifest.json"), invalidManifests.get(i), StandardCharsets.UTF_8);
            IllegalStateException ex = assertThrows(IllegalStateException.class,
                    () -> ManagedLocalAiCache.withLock(cache, Duration.ofSeconds(1),
                            () -> ManagedLocalAiCache.verify(cache, "a")));
            assertEquals(IllegalStateException.class, ex.getClass());
        }
    }

    @Test
    void rejectsManifestWhenManifestPathIsDirectory() throws Exception {
        Path cache = temp.resolve("dir-manifest");
        Files.createDirectories(cache.resolve("owner-manifest.json"));
        IllegalStateException ex = assertThrows(IllegalStateException.class,
                () -> ManagedLocalAiCache.withLock(cache, Duration.ofSeconds(1),
                        () -> ManagedLocalAiCache.verify(cache, "a")));
        assertTrue(ex.getMessage().contains("regular file"));
    }
}
