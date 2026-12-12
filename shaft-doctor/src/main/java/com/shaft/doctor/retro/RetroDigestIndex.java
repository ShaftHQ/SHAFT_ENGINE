package com.shaft.doctor.retro;

import tools.jackson.databind.ObjectMapper;
import tools.jackson.databind.SerializationFeature;
import tools.jackson.databind.json.JsonMapper;

import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.List;
import java.util.Map;

/**
 * Builds and persists the compact {@code <= 4,096 B} active retrospective digest at
 * {@code .shaft/retrospectives/index.digest.json}, containing only {@code open} / {@code in_progress}
 * items with {@code strikeCount >= 2}.
 */
public final class RetroDigestIndex {
    /** Hard UTF-8 byte ceiling for {@code .shaft/retrospectives/index.digest.json}. */
    public static final int MAX_DIGEST_BYTES = 4_096;
    /** Hard UTF-8 byte ceiling for compact L0/preflight briefs. */
    public static final int MAX_BRIEF_BYTES = 600;

    private static final ObjectMapper COMPACT_JSON = JsonMapper.builder()
            .enable(SerializationFeature.ORDER_MAP_ENTRIES_BY_KEYS)
            .build();

    private static final Map<String, Integer> SEVERITY_RANK = Map.of(
            "critical", 4,
            "high", 3,
            "medium", 2,
            "low", 1);

    private RetroDigestIndex() {
    }

    /**
     * Filters, prioritizes, and compacts persistent retrospective items into a digest guaranteed
     * to serialize within {@link #MAX_DIGEST_BYTES} UTF-8 bytes.
     *
     * @param allItems candidate items
     * @return serialized UTF-8 JSON string ({@code <= 4,096 B})
     */
    public static String buildDigestJson(List<RetroModels.RetroItem> allItems) {
        List<RetroModels.RetroItem> active = selectActiveStrikeTwoItems(allItems);
        int totalActive = active.size();

        String fullAttempt = serializeAttempt(active, totalActive, 96, 3, 2, active.size());
        if (utf8Length(fullAttempt) <= MAX_DIGEST_BYTES) {
            return fullAttempt;
        }
        String trimmedAttempt = serializeAttempt(active, totalActive, 64, 1, 1, active.size());
        if (utf8Length(trimmedAttempt) <= MAX_DIGEST_BYTES) {
            return trimmedAttempt;
        }
        int high = active.size();
        int low = 0;
        String best = serializeAttempt(List.of(), totalActive, 48, 0, 0, 0);
        while (low <= high) {
            int mid = (low + high) >>> 1;
            String candidate = serializeAttempt(active, totalActive, 56, 1, 0, mid);
            if (utf8Length(candidate) <= MAX_DIGEST_BYTES) {
                best = candidate;
                low = mid + 1;
            } else {
                high = mid - 1;
            }
        }
        return best;
    }

    /**
     * Writes {@code .shaft/retrospectives/index.digest.json} atomically when active persistent items
     * exist or when an existing digest file needs updating.
     *
     * @param workspaceRoot workspace root
     * @param persistentItems all persistent items
     * @return path to {@code index.digest.json}
     * @throws IOException when writing fails
     */
    public static Path writeDigest(Path workspaceRoot, List<RetroModels.RetroItem> persistentItems) throws IOException {
        Path digestFile = DurableStatePaths.retroDigestFile(workspaceRoot);
        if ((persistentItems == null || persistentItems.isEmpty()) && !Files.exists(digestFile)) {
            return digestFile;
        }
        String json = buildDigestJson(persistentItems == null ? List.of() : persistentItems);
        DurableStatePaths.atomicWriteString(digestFile, json);
        return digestFile;
    }

    /**
     * Selects and sorts active Strike-2+ items ({@code open} or {@code in_progress}, {@code strikeCount >= 2}).
     *
     * @param items candidate items
     * @return prioritized immutable list
     */
    public static List<RetroModels.RetroItem> selectActiveStrikeTwoItems(List<RetroModels.RetroItem> items) {
        if (items == null || items.isEmpty()) {
            return List.of();
        }
        return items.stream()
                .filter(item -> item != null && item.persistent())
                .filter(item -> RetroModels.isActiveStatus(item.status()))
                .filter(item -> item.strikeCount() >= 2)
                .sorted(itemPriorityComparator())
                .toList();
    }

    /**
     * Renders a compact actionable text brief ({@code 0 B} when {@code matchingActiveItems} is empty,
     * and strictly {@code <= 600 B} UTF-8 when non-empty).
     *
     * @param matchingActiveItems prioritized matching active items
     * @param top maximum items to render
     * @return {@code ""} when clean, else {@code <= 600 B} UTF-8 digest
     */
    public static String formatCompactBrief(List<RetroModels.RetroItem> matchingActiveItems, int top) {
        if (matchingActiveItems == null || matchingActiveItems.isEmpty()) {
            return "";
        }
        int limit = top <= 0 ? 3 : Math.min(top, 10);
        List<RetroModels.RetroItem> sorted = matchingActiveItems.stream()
                .sorted(itemPriorityComparator())
                .limit(limit)
                .toList();
        StringBuilder out = new StringBuilder();
        for (RetroModels.RetroItem item : sorted) {
            String line = formatBriefLine(item);
            String candidate = out.isEmpty() ? line : out + "\n" + line;
            if (utf8Length(candidate) > MAX_BRIEF_BYTES) {
                if (out.isEmpty()) {
                    return clipUtf8(line, MAX_BRIEF_BYTES);
                }
                break;
            }
            if (!out.isEmpty()) {
                out.append('\n');
            }
            out.append(line);
        }
        return out.toString();
    }

    /**
     * Priority comparator ordering items by severity descending, strike count descending,
     * recurrence count descending, and ID ascending.
     *
     * @return deterministic comparator
     */
    public static Comparator<RetroModels.RetroItem> itemPriorityComparator() {
        return Comparator
                .comparingInt((RetroModels.RetroItem item) -> SEVERITY_RANK.getOrDefault(item.severity(), 0))
                .reversed()
                .thenComparing(Comparator.comparingInt(RetroModels.RetroItem::strikeCount).reversed())
                .thenComparing(Comparator.comparingInt(RetroModels.RetroItem::recurrenceCount).reversed())
                .thenComparing(RetroModels.RetroItem::id);
    }

    private static String formatBriefLine(RetroModels.RetroItem item) {
        String shortTitle = clipChars(item.title(), 90);
        String fileHint = item.impactedFiles().isEmpty() ? "" : " [" + item.impactedFiles().get(0) + "]";
        return item.id() + " (" + item.severity() + "/" + item.surface()
                + ", strikes=" + item.strikeCount() + "): " + shortTitle + fileHint;
    }

    private static String serializeAttempt(
            List<RetroModels.RetroItem> active,
            int totalActive,
            int titleCap,
            int maxFiles,
            int maxTests,
            int keepItems) {
        List<RetroModels.DigestEntry> entries = new ArrayList<>();
        int count = Math.min(keepItems, active.size());
        for (int i = 0; i < count; i++) {
            RetroModels.RetroItem item = active.get(i);
            List<String> files = maxFiles <= 0
                    ? List.of()
                    : item.impactedFiles().subList(0, Math.min(maxFiles, item.impactedFiles().size()));
            List<String> tests = maxTests <= 0
                    ? List.of()
                    : item.linkedTests().subList(0, Math.min(maxTests, item.linkedTests().size()));
            entries.add(new RetroModels.DigestEntry(
                    item.id(),
                    item.status(),
                    item.severity(),
                    item.surface(),
                    item.causeCategory(),
                    item.strikeCount(),
                    item.recurrenceCount(),
                    clipChars(item.title(), titleCap),
                    files,
                    tests));
        }
        RetroModels.DigestDocument doc = new RetroModels.DigestDocument(
                RetroModels.DIGEST_SCHEMA_VERSION,
                totalActive,
                count < totalActive,
                entries);
        return COMPACT_JSON.writeValueAsString(doc) + "\n";
    }

    private static String clipChars(String text, int maxChars) {
        String clean = text == null ? "" : text.replaceAll("\\s+", " ").trim();
        if (clean.length() <= maxChars) {
            return clean;
        }
        return clean.substring(0, Math.max(1, maxChars - 3)).trim() + "...";
    }

    private static String clipUtf8(String text, int maxBytes) {
        byte[] bytes = text.getBytes(StandardCharsets.UTF_8);
        if (bytes.length <= maxBytes) {
            return text;
        }
        int end = Math.min(text.length(), maxBytes);
        while (end > 0 && text.substring(0, end).getBytes(StandardCharsets.UTF_8).length > maxBytes - 3) {
            end--;
        }
        return text.substring(0, Math.max(0, end)) + "...";
    }

    private static int utf8Length(String text) {
        return text.getBytes(StandardCharsets.UTF_8).length;
    }
}
