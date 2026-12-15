package com.shaft.commandline.dashboard;

import org.jspecify.annotations.Nullable;

import java.time.ZonedDateTime;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.Locale;
import java.util.Map;

/**
 * Zero-dependency 5-field POSIX cron parser and next-run evaluator.
 * Format: {@code minute hour dayOfMonth month dayOfWeek} (Sunday = 0, 7, or SUN; MON..SAT = 1..6).
 */
final class DashboardCronExpression {

    private static final Map<String, Integer> DOW_NAMES = Map.of(
            "SUN", 0, "MON", 1, "TUE", 2, "WED", 3, "THU", 4, "FRI", 5, "SAT", 6
    );
    private static final String[] DAY_LABELS = {"Sun", "Mon", "Tue", "Wed", "Thu", "Fri", "Sat"};

    private final boolean[] minutes;
    private final boolean[] hours;
    private final boolean[] daysOfMonth;
    private final boolean[] months;
    private final boolean[] daysOfWeek;
    private final boolean domWildcard;
    private final boolean dowWildcard;

    private DashboardCronExpression(
            boolean[] minutes,
            boolean[] hours,
            boolean[] daysOfMonth,
            boolean[] months,
            boolean[] daysOfWeek,
            boolean domWildcard,
            boolean dowWildcard) {
        this.minutes = minutes;
        this.hours = hours;
        this.daysOfMonth = daysOfMonth;
        this.months = months;
        this.daysOfWeek = daysOfWeek;
        this.domWildcard = domWildcard;
        this.dowWildcard = dowWildcard;
    }

    /**
     * Parses a 5-field POSIX cron expression.
     *
     * @param expr 5-field cron string ({@code min hour dom mon dow})
     * @return compiled cron matcher
     * @throws IllegalArgumentException if the expression syntax or ranges are invalid
     */
    static DashboardCronExpression parse(@Nullable String expr) {
        if (expr == null || expr.isBlank()) {
            throw new IllegalArgumentException("Cron expression cannot be blank");
        }
        String[] parts = expr.trim().split("\\s+", -1);
        if (parts.length != 5) {
            throw new IllegalArgumentException(
                    "Cron expression must have 5 fields (min hour dom mon dow), got " + parts.length);
        }
        boolean[] mins = parseField(parts[0], 0, 59, Map.of());
        boolean[] hrs = parseField(parts[1], 0, 23, Map.of());
        boolean domWild = "*".equals(parts[2].trim());
        boolean[] dom = parseField(parts[2], 1, 31, Map.of());
        boolean[] mon = parseField(parts[3], 1, 12, Map.of());
        boolean dowWild = "*".equals(parts[4].trim());
        boolean[] dowRaw = parseField(parts[4], 0, 7, DOW_NAMES);
        boolean[] dow = Arrays.copyOf(dowRaw, 7);
        if (dowRaw.length > 7 && dowRaw[7]) {
            dow[0] = true;
        }
        return new DashboardCronExpression(mins, hrs, dom, mon, dow, domWild, dowWild);
    }

    /**
     * Checks whether the given timestamp matches this cron expression at minute granularity.
     *
     * @param dt timestamp to test
     * @return {@code true} when all 5 fields match
     */
    boolean matches(ZonedDateTime dt) {
        int dow = dt.getDayOfWeek().getValue() % 7;
        return minutes[dt.getMinute()]
                && hours[dt.getHour()]
                && months[dt.getMonthValue()]
                && matchesDay(dt.getDayOfMonth(), dow);
    }

    private boolean matchesDay(int dom, int dow) {
        if (domWildcard && dowWildcard) {
            return true;
        }
        if (domWildcard) {
            return daysOfWeek[dow];
        }
        if (dowWildcard) {
            return daysOfMonth[dom];
        }
        return daysOfMonth[dom] || daysOfWeek[dow];
    }

    /**
     * Computes up to {@code count} upcoming firing timestamps strictly after {@code from}.
     *
     * @param from  starting timestamp
     * @param count number of timestamps to collect
     * @return ordered list of next fire timestamps within 366 days
     */
    List<ZonedDateTime> nextN(ZonedDateTime from, int count) {
        List<ZonedDateTime> res = new ArrayList<>(Math.max(0, count));
        ZonedDateTime cursor = from.withSecond(0).withNano(0).plusMinutes(1);
        ZonedDateTime limit = cursor.plusDays(366);
        while (res.size() < count && cursor.isBefore(limit)) {
            if (!months[cursor.getMonthValue()]) {
                cursor = cursor.plusMonths(1).withDayOfMonth(1).withHour(0).withMinute(0);
                continue;
            }
            if (!matchesDay(cursor.getDayOfMonth(), cursor.getDayOfWeek().getValue() % 7)) {
                cursor = cursor.plusDays(1).withHour(0).withMinute(0);
                continue;
            }
            if (!hours[cursor.getHour()]) {
                cursor = cursor.plusHours(1).withMinute(0);
                continue;
            }
            if (minutes[cursor.getMinute()]) {
                res.add(cursor);
            }
            cursor = cursor.plusMinutes(1);
        }
        return res;
    }

    /**
     * Produces a concise human-readable English summary of a 5-field cron expression.
     *
     * @param expr 5-field cron string
     * @return human-readable description
     */
    static String describe(@Nullable String expr) {
        parse(expr);
        String trimmed = expr == null ? "" : expr.trim();
        String[] parts = trimmed.split("\\s+", -1);
        String minF = parts[0];
        String hrF = parts[1];
        String domF = parts[2];
        String monF = parts[3];
        String dowF = parts[4];

        if ("*".equals(domF) && "*".equals(monF) && "*".equals(dowF)) {
            return describeEveryDay(minF, hrF, trimmed);
        }
        if ("*".equals(domF) && "*".equals(monF) && isDigits(minF) && isDigits(hrF)) {
            String days = formatDowList(dowF);
            if (!days.isEmpty()) {
                return String.format(Locale.ROOT, "Every %s at %02d:%02d",
                        days, parseIntAtom(hrF, hrF), parseIntAtom(minF, minF));
            }
        }
        return "Cron (" + trimmed + ")";
    }

    private static String describeEveryDay(String minF, String hrF, String raw) {
        if (minF.startsWith("*/") && "*".equals(hrF)) {
            return "Every " + minF.substring(2) + " minutes";
        }
        if (hrF.startsWith("*/") && "0".equals(minF)) {
            return "Every " + hrF.substring(2) + " hours";
        }
        if (isDigits(minF) && isDigits(hrF)) {
            return String.format(Locale.ROOT, "Every day at %02d:%02d",
                    parseIntAtom(hrF, hrF), parseIntAtom(minF, minF));
        }
        return "Cron (" + raw + ")";
    }

    private static String formatDowList(String dowF) {
        StringBuilder days = new StringBuilder();
        for (String tok : dowF.split(",", -1)) {
            Integer idx = resolveDowIndex(tok.trim().toUpperCase(Locale.ROOT));
            if (idx != null) {
                if (days.length() > 0) {
                    days.append(", ");
                }
                days.append(DAY_LABELS[idx]);
            }
        }
        return days.toString();
    }

    private static @Nullable Integer resolveDowIndex(String key) {
        Integer idx = DOW_NAMES.get(key);
        if (idx != null) {
            return idx;
        }
        return isDigits(key) ? parseIntAtom(key, key) % 7 : null;
    }

    private static boolean[] parseField(String token, int min, int max, Map<String, Integer> aliases) {
        boolean[] bits = new boolean[max + 1];
        String trimmed = token == null ? "" : token.trim();
        if (trimmed.isEmpty()) {
            throw new IllegalArgumentException("Empty cron field");
        }
        for (String part : trimmed.split(",", -1)) {
            applySegment(part.trim(), token, min, max, aliases, bits);
        }
        return bits;
    }

    private static void applySegment(
            String segment, String rawToken, int min, int max, Map<String, Integer> aliases, boolean[] bits) {
        if (segment.isEmpty()) {
            throw new IllegalArgumentException("Invalid comma segment in cron field: " + rawToken);
        }
        int step = 1;
        String expr = segment;
        int slash = segment.indexOf('/');
        if (slash >= 0) {
            step = parseStep(segment.substring(slash + 1).trim(), segment);
            expr = segment.substring(0, slash).trim();
        }
        int[] range = parseRange(expr, slash >= 0, min, max, aliases);
        for (int v = range[0]; v <= range[1]; v += step) {
            bits[v] = true;
        }
    }

    private static int parseStep(String stepStr, String segment) {
        try {
            int step = Integer.parseInt(stepStr);
            if (step <= 0) {
                throw new IllegalArgumentException("Cron step must be positive: " + segment);
            }
            return step;
        } catch (NumberFormatException e) {
            throw new IllegalArgumentException("Invalid cron step: " + segment, e);
        }
    }

    private static int[] parseRange(String expr, boolean hasSlash, int min, int max, Map<String, Integer> aliases) {
        if ("*".equals(expr)) {
            return new int[]{min, max};
        }
        int dash = expr.indexOf('-');
        if (dash >= 0) {
            int start = parseAtom(expr.substring(0, dash), min, max, aliases);
            int end = parseAtom(expr.substring(dash + 1), min, max, aliases);
            if (end < start) {
                throw new IllegalArgumentException("Invalid descending cron range: " + expr);
            }
            return new int[]{start, end};
        }
        int start = parseAtom(expr, min, max, aliases);
        return new int[]{start, hasSlash ? max : start};
    }

    private static int parseAtom(String raw, int min, int max, Map<String, Integer> aliases) {
        String key = raw.trim().toUpperCase(Locale.ROOT);
        Integer aliased = aliases.get(key);
        int val = aliased != null ? aliased : parseIntAtom(key, raw);
        if (val < min || val > max) {
            throw new IllegalArgumentException("Cron value out of range [" + min + ".." + max + "]: " + raw);
        }
        return val;
    }

    private static int parseIntAtom(String key, String raw) {
        try {
            return Integer.parseInt(key);
        } catch (NumberFormatException e) {
            throw new IllegalArgumentException("Invalid cron token: " + raw, e);
        }
    }

    private static boolean isDigits(@Nullable String s) {
        if (s == null || s.isEmpty()) {
            return false;
        }
        for (int i = 0; i < s.length(); i++) {
            if (!Character.isDigit(s.charAt(i))) {
                return false;
            }
        }
        return true;
    }
}
