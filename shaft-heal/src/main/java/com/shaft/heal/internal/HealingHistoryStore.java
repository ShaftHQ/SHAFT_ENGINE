package com.shaft.heal.internal;

import tools.jackson.databind.ObjectMapper;
import tools.jackson.databind.SerializationFeature;
import tools.jackson.databind.json.JsonMapper;
import com.shaft.heal.HealingConfiguration;
import com.shaft.heal.model.HealingContext;
import com.shaft.heal.model.HealingPlatform;
import com.shaft.heal.model.LocatorFingerprint;

import java.io.IOException;
import java.nio.ByteBuffer;
import java.nio.charset.StandardCharsets;
import java.nio.channels.FileChannel;
import java.nio.file.AtomicMoveNotSupportedException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardCopyOption;
import java.nio.file.StandardOpenOption;
import java.time.Instant;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.concurrent.ConcurrentHashMap;
import java.util.concurrent.locks.ReentrantLock;
import java.util.function.Supplier;

final class HealingHistoryStore {
    private static final Object LOCK = new Object();
    private static final ConcurrentHashMap<Path, ReentrantLock> JVM_FILE_LOCKS = new ConcurrentHashMap<>();
    private static final ObjectMapper JSON = new ObjectMapper();
    private static final ObjectMapper CHECKSUM_JSON = JsonMapper.builder()
            .enable(SerializationFeature.ORDER_MAP_ENTRIES_BY_KEYS)
            .build();
    private final HealingConfiguration configuration;

    HealingHistoryStore(HealingConfiguration configuration) {
        this.configuration = configuration;
    }

    Optional<HistoryRecord> find(String pageKey, String originalLocator, String context) {
        if (!configuration.historyEnabled()) {
            return Optional.empty();
        }
        String key = key(pageKey, originalLocator, context);
        synchronized (LOCK) {
            return withFileLock(() -> load().records().stream()
                    .filter(record -> record.key().equals(key))
                    .filter(this::valid)
                    .findFirst());
        }
    }

    Optional<HealingHistorySummary> summary(String pageKey, String originalLocator, String context) {
        if (!configuration.historyEnabled()) {
            return Optional.empty();
        }
        return find(pageKey, originalLocator, context).map(record -> {
            List<HistoryOutcome> outcomes = record.outcomes();
            int consecutiveHeals = 0;
            for (int i = outcomes.size() - 1; i >= 0; i--) {
                if ("healed-and-passed".equals(outcomes.get(i).result())) {
                    consecutiveHeals++;
                } else {
                    break;
                }
            }
            long acceptedCount = outcomes.stream()
                    .filter(outcome -> "healed-and-passed".equals(outcome.result()))
                    .count();
            double acceptanceRate = outcomes.isEmpty() ? 0.0 : (double) acceptedCount / outcomes.size();
            boolean isPromotionCandidate = consecutiveHeals >= 3;
            return new HealingHistorySummary(consecutiveHeals, acceptanceRate, isPromotionCandidate);
        });
    }

    void save(
            String pageKey,
            String originalLocator,
            String context,
            LocatorFingerprint fingerprint,
            String visualReference) {
        save(pageKey, originalLocator, context, null, fingerprint, visualReference);
    }

    void save(
            String pageKey,
            String originalLocator,
            String context,
            HealingContext contextMetadata,
            LocatorFingerprint fingerprint,
            String visualReference) {
        if (!configuration.historyEnabled()) {
            return;
        }
        synchronized (LOCK) {
            withFileLock(() -> {
                HistoryDocument document = load();
                Map<String, HistoryRecord> records = new LinkedHashMap<>();
                document.records().stream().filter(this::retained).filter(this::valid)
                        .forEach(record -> records.put(record.key(), record));
                String recordKey = key(pageKey, originalLocator, context);
                List<HistoryOutcome> existingOutcomes = records.containsKey(recordKey)
                        ? records.get(recordKey).outcomes()
                        : List.of();
                HistoryRecord record = new HistoryRecord(
                        HistoryRecord.CURRENT_SCHEMA_VERSION,
                        recordKey,
                        pageKey,
                        originalLocator,
                        context,
                        contextMetadata,
                        fingerprint,
                        visualReference,
                        Instant.now().toString(),
                        "",
                        existingOutcomes);
                records.put(record.key(), record.withChecksum(checksum(record)));
                List<HistoryRecord> retained = records.values().stream()
                        .sorted(Comparator.comparing(HistoryRecord::updatedAt).reversed())
                        .limit(configuration.historyMaxEntries())
                        .toList();
                write(new HistoryDocument(HistoryDocument.CURRENT_SCHEMA_VERSION, retained));
                return null;
            });
        }
    }

    void recordOutcome(String pageKey, String originalLocator, String context, String result) {
        if (!configuration.historyEnabled()) {
            return;
        }
        synchronized (LOCK) {
            withFileLock(() -> {
                HistoryDocument document = load();
                String recordKey = key(pageKey, originalLocator, context);
                Optional<HistoryRecord> existing = document.records().stream()
                        .filter(record -> record.key().equals(recordKey))
                        .filter(this::valid)
                        .findFirst();
                HistoryRecord updated = existing
                        .map(record -> record.withOutcome(new HistoryOutcome(result, Instant.now().toString())))
                        .orElseGet(() -> new HistoryRecord(
                                HistoryRecord.CURRENT_SCHEMA_VERSION,
                                recordKey,
                                pageKey,
                                originalLocator,
                                context,
                                null,
                                new LocatorFingerprint(
                                        LocatorFingerprint.CURRENT_SCHEMA_VERSION,
                                        "",
                                        "",
                                        "",
                                        "",
                                        "",
                                        "",
                                        "",
                                        "",
                                        "",
                                        "",
                                        Map.of(),
                                        Map.of(),
                                        ""),
                                "",
                                Instant.now().toString(),
                                "",
                                List.of(new HistoryOutcome(result, Instant.now().toString()))));
                updated = updated.withChecksum(checksum(updated));
                Map<String, HistoryRecord> records = new LinkedHashMap<>();
                document.records().stream()
                        .filter(record -> !record.key().equals(recordKey))
                        .filter(this::retained)
                        .filter(this::valid)
                        .forEach(record -> records.put(record.key(), record));
                records.put(updated.key(), updated);
                List<HistoryRecord> retained = records.values().stream()
                        .sorted(Comparator.comparing(HistoryRecord::updatedAt).reversed())
                        .limit(configuration.historyMaxEntries())
                        .toList();
                write(new HistoryDocument(HistoryDocument.CURRENT_SCHEMA_VERSION, retained));
                return null;
            });
        }
    }

    static String key(String pageKey, String originalLocator, String context) {
        return HealingSupport.sha256(pageKey + "\n" + originalLocator + "\n" + context);
    }

    private Path resolveReadableHistoryPath() {
        Path primary = configuration.historyPath();
        if (Files.isRegularFile(primary)) {
            return primary;
        }
        Optional<Path> durable = configuration.durableHistoryPath();
        if (durable.isPresent() && Files.isRegularFile(durable.get())) {
            return durable.get();
        }
        return primary;
    }

    private HistoryDocument load() {
        Path primary = configuration.historyPath();
        Path source = resolveReadableHistoryPath();
        if (!Files.isRegularFile(source)) {
            return new HistoryDocument(HistoryDocument.CURRENT_SCHEMA_VERSION, List.of());
        }
        try {
            HistoryDocument document = JSON.readValue(source.toFile(), HistoryDocument.class);
            if (HistoryDocument.CURRENT_SCHEMA_VERSION.equals(document.schemaVersion())) {
                if (!source.equals(primary)) {
                    writeSingleAtomically(primary, JSON.writerWithDefaultPrettyPrinter().writeValueAsString(document) + "\n");
                }
                return document;
            }
            if ("1.0".equals(document.schemaVersion())) {
                HistoryDocument migrated = migrate(document);
                write(migrated);
                return migrated;
            }
            quarantine(source);
            return empty();
        } catch (RuntimeException exception) {
            quarantine(source);
            return empty();
        }
    }

    private void write(HistoryDocument document) {
        try {
            String payload = JSON.writerWithDefaultPrettyPrinter().writeValueAsString(document) + "\n";
            Path primary = configuration.historyPath();
            writeSingleAtomically(primary, payload);
            Optional<Path> durable = configuration.durableHistoryPath();
            if (durable.isPresent() && !durable.get().equals(primary.toAbsolutePath().normalize())) {
                writeSingleAtomically(durable.get(), payload);
            }
        } catch (RuntimeException ignored) {
            // Optional history must never change the action result.
        }
    }

    private static void writeSingleAtomically(Path target, String payload) {
        Path absolute = target.toAbsolutePath().normalize();
        Path parent = absolute.getParent();
        if (parent == null) {
            return;
        }
        Path temporary = null;
        try {
            Files.createDirectories(parent);
            temporary = Files.createTempFile(parent, ".shaft-heal-", ".tmp");
            byte[] bytes = payload.getBytes(StandardCharsets.UTF_8);
            try (FileChannel channel = FileChannel.open(
                    temporary, StandardOpenOption.WRITE, StandardOpenOption.TRUNCATE_EXISTING)) {
                ByteBuffer buffer = ByteBuffer.wrap(bytes);
                while (buffer.hasRemaining()) {
                    channel.write(buffer);
                }
                channel.force(true);
            }
            moveAtomically(temporary, absolute);
            temporary = null;
        } catch (IOException ignored) {
            // Optional history must never change the action result.
        } finally {
            if (temporary != null) {
                try {
                    Files.deleteIfExists(temporary);
                } catch (IOException ignored) {
                    // Best-effort temporary file cleanup.
                }
            }
        }
    }

    private static void moveAtomically(Path source, Path target) throws IOException {
        try {
            Files.move(source, target, StandardCopyOption.ATOMIC_MOVE, StandardCopyOption.REPLACE_EXISTING);
        } catch (AtomicMoveNotSupportedException exception) {
            Files.move(source, target, StandardCopyOption.REPLACE_EXISTING);
        }
    }

    private boolean valid(HistoryRecord record) {
        return HistoryRecord.CURRENT_SCHEMA_VERSION.equals(record.schemaVersion())
                && record.checksum().equals(checksum(record));
    }

    private boolean retained(HistoryRecord record) {
        try {
            Instant cutoff = Instant.now().minus(configuration.historyRetention());
            return Instant.parse(record.updatedAt()).isAfter(cutoff);
        } catch (RuntimeException exception) {
            return false;
        }
    }

    private static String checksum(HistoryRecord record) {
        try {
            Map<String, Object> content = new LinkedHashMap<>();
            content.put("schemaVersion", record.schemaVersion());
            content.put("key", record.key());
            content.put("pageKey", record.pageKey());
            content.put("originalLocator", record.originalLocator());
            content.put("context", record.context());
            content.put("contextMetadata", record.contextMetadata());
            content.put("fingerprint", record.fingerprint());
            content.put("visualReference", record.visualReference());
            content.put("updatedAt", record.updatedAt());
            content.put("outcomes", record.outcomes());
            return HealingSupport.sha256(CHECKSUM_JSON.writeValueAsString(content));
        } catch (RuntimeException exception) {
            return "";
        }
    }

    private HistoryDocument migrate(HistoryDocument legacy) {
        List<HistoryRecord> records = legacy.records().stream()
                .filter(this::validLegacy)
                .map(this::migrate)
                .sorted(Comparator.comparing(HistoryRecord::updatedAt).reversed())
                .limit(configuration.historyMaxEntries())
                .toList();
        return new HistoryDocument(HistoryDocument.CURRENT_SCHEMA_VERSION, records);
    }

    private HistoryRecord migrate(HistoryRecord legacy) {
        LocatorFingerprint old = legacy.fingerprint();
        LocatorFingerprint fingerprint = new LocatorFingerprint(
                LocatorFingerprint.CURRENT_SCHEMA_VERSION,
                old.tagName(),
                old.accessibleName(),
                old.associatedLabel(),
                old.visibleText(),
                old.id(),
                old.name(),
                old.role(),
                old.type(),
                old.placeholder(),
                old.title(),
                old.testIds(),
                old.semanticAttributes(),
                old.domPathChecksum(),
                HealingPlatform.WEB,
                Map.of(),
                old.bounds(),
                true,
                true,
                old.selected(),
                "");
        HealingContext contextMetadata = new HealingContext(
                HealingContext.CURRENT_SCHEMA_VERSION,
                HealingPlatform.WEB,
                "",
                "",
                "",
                "",
                contextValue(legacy.context(), "frame"),
                contextValue(legacy.context(), "shadowHost"),
                contextValue(legacy.context(), "shadowContent"));
        HistoryRecord migrated = new HistoryRecord(
                HistoryRecord.CURRENT_SCHEMA_VERSION,
                legacy.key(),
                legacy.pageKey(),
                legacy.originalLocator(),
                legacy.context(),
                contextMetadata,
                fingerprint,
                legacy.visualReference(),
                legacy.updatedAt(),
                "",
                legacy.outcomes());
        return migrated.withChecksum(checksum(migrated));
    }

    private boolean validLegacy(HistoryRecord record) {
        return "1.0".equals(record.schemaVersion())
                && record.checksum().equals(legacyChecksum(record));
    }

    private static String legacyChecksum(HistoryRecord record) {
        try {
            LocatorFingerprint fingerprint = record.fingerprint();
            Map<String, Object> legacyFingerprint = new LinkedHashMap<>();
            legacyFingerprint.put("schemaVersion", fingerprint.schemaVersion());
            legacyFingerprint.put("tagName", fingerprint.tagName());
            legacyFingerprint.put("accessibleName", fingerprint.accessibleName());
            legacyFingerprint.put("associatedLabel", fingerprint.associatedLabel());
            legacyFingerprint.put("visibleText", fingerprint.visibleText());
            legacyFingerprint.put("id", fingerprint.id());
            legacyFingerprint.put("name", fingerprint.name());
            legacyFingerprint.put("role", fingerprint.role());
            legacyFingerprint.put("type", fingerprint.type());
            legacyFingerprint.put("placeholder", fingerprint.placeholder());
            legacyFingerprint.put("title", fingerprint.title());
            legacyFingerprint.put("testIds", fingerprint.testIds());
            legacyFingerprint.put("semanticAttributes", fingerprint.semanticAttributes());
            legacyFingerprint.put("domPathChecksum", fingerprint.domPathChecksum());
            Map<String, Object> content = new LinkedHashMap<>();
            content.put("schemaVersion", record.schemaVersion());
            content.put("key", record.key());
            content.put("pageKey", record.pageKey());
            content.put("originalLocator", record.originalLocator());
            content.put("context", record.context());
            content.put("fingerprint", legacyFingerprint);
            content.put("visualReference", record.visualReference());
            content.put("updatedAt", record.updatedAt());
            return HealingSupport.sha256(JSON.writeValueAsString(content));
        } catch (RuntimeException exception) {
            return "";
        }
    }

    private <T> T withFileLock(Supplier<T> action) {
        Path path = configuration.historyPath().toAbsolutePath().normalize();
        Path parent = path.getParent();
        if (parent == null) {
            return action.get();
        }
        Path lockDir = configuration.durableHistoryPath()
                .map(Path::getParent)
                .map(Path::getParent)
                .map(p -> p.resolve(".locks"))
                .orElseGet(() -> parent.resolve(".locks"));
        Path lockPath = lockDir.resolve(path.getFileName() + ".lock").toAbsolutePath().normalize();
        ReentrantLock jvmLock = JVM_FILE_LOCKS.computeIfAbsent(lockPath, ignored -> new ReentrantLock());
        jvmLock.lock();
        try {
            Files.createDirectories(lockDir);
            try (FileChannel channel = FileChannel.open(
                    lockPath,
                    StandardOpenOption.CREATE,
                    StandardOpenOption.WRITE);
                 var ignored = channel.lock()) {
                return action.get();
            }
        } catch (IOException exception) {
            return action.get();
        } finally {
            jvmLock.unlock();
        }
    }

    private static HistoryDocument empty() {
        return new HistoryDocument(HistoryDocument.CURRENT_SCHEMA_VERSION, List.of());
    }

    private static String contextValue(String context, String name) {
        if (context == null || context.isBlank()) {
            return "";
        }
        String prefix = name + "=";
        for (String item : context.split(";")) {
            if (item.startsWith(prefix)) {
                return item.substring(prefix.length());
            }
        }
        return "";
    }

    private static void quarantine(Path path) {
        try {
            Path parent = path.getParent();
            Path fileName = path.getFileName();
            if (parent == null || fileName == null || !Files.exists(path)) {
                return;
            }
            String corruptPrefix = fileName + ".corrupt-";
            Path target = parent.resolve(corruptPrefix + System.currentTimeMillis());
            Files.move(path, target, StandardCopyOption.REPLACE_EXISTING);
            try (var candidates = Files.list(parent)) {
                List<Path> old = candidates
                        .filter(value -> {
                            Path candidateName = value.getFileName();
                            return candidateName != null && candidateName.toString().startsWith(corruptPrefix);
                        })
                        .sorted(Comparator.comparingLong(HealingHistoryStore::lastModified).reversed())
                        .skip(3)
                        .toList();
                for (Path candidate : old) {
                    Files.deleteIfExists(candidate);
                }
            }
        } catch (IOException ignored) {
            // Corrupt optional history is ignored when quarantine is unavailable.
        }
    }

    private static long lastModified(Path path) {
        try {
            return Files.getLastModifiedTime(path).toMillis();
        } catch (IOException exception) {
            return 0;
        }
    }
}
