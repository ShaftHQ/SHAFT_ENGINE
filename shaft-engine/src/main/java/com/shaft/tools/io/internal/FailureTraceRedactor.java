package com.shaft.tools.io.internal;

import java.lang.ref.WeakReference;
import java.math.BigDecimal;
import java.util.ArrayDeque;
import java.util.ArrayList;
import java.util.Collections;
import java.util.IdentityHashMap;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * Package-private sensitive-value redaction and persistent browser-sensitivity tracking extracted
 * from {@link FailureTraceReporter}.
 */
final class FailureTraceRedactor {
    private static final Pattern AUTHORIZATION_PATTERN =
            Pattern.compile("(?i)(authorization\\s*[:=]\\s*)(bearer\\s+)?[^\\s,;]+");
    private static final Pattern COOKIE_PATTERN =
            Pattern.compile("(?i)(cookie|set-cookie)(\\s*[:=]\\s*)[^\\n\\r]+");
    private static final Pattern URL_CREDENTIAL_PATTERN =
            Pattern.compile("(?i)(://[^:/\\s]+:)[^@/\\s]+(@)");
    private static final Pattern SECRET_ASSIGNMENT_PATTERN = Pattern.compile(
            "(?i)(password|passwd|pwd|secret|token|access[_-]?key|api[_-]?key)(\\s*[:=]\\s*)[^\\s,;&\"'<>()\\[\\]{}]+");
    private static final Pattern SECRET_ATTRIBUTE_PATTERN = Pattern.compile(
            "(?i)((?:password|passwd|pwd|secret|token|access[_-]?key|api[_-]?key)\\s*=\\s*[\"'])[^\"']*([\"'])");
    private static final Pattern SECRET_JSON_PATTERN = Pattern.compile(
            "(?i)(\"(?:password|passwd|pwd|secret|token|access[_-]?key|api[_-]?key)\"\\s*:\\s*\")[^\"]*(\")");
    private static final Pattern NUMERIC_TOKEN_PATTERN = Pattern.compile(
            "(?<![\\d.+\\-])([+\\-]?(?:\\d++(?:\\.\\d*+)?|\\.\\d++)(?:[eE][+\\-]?\\d++)?)"
                    + "(?![\\d.]|[eE][+\\-]?\\d)");

    static final ThreadLocal<LinkedHashSet<String>> EXACT_SENSITIVE_VALUES =
            ThreadLocal.withInitial(LinkedHashSet::new);
    static final ThreadLocal<LinkedHashSet<String>> SOURCE_SENSITIVE_VALUES =
            ThreadLocal.withInitial(LinkedHashSet::new);
    private static final ThreadLocal<Set<Throwable>> SENSITIVE_THROWABLES =
            ThreadLocal.withInitial(() -> Collections.newSetFromMap(new IdentityHashMap<>()));
    private static final ThreadLocal<Boolean> SUPPRESS_SENSITIVE_BROWSER_ARTIFACTS =
            ThreadLocal.withInitial(() -> false);
    private static final ThreadLocal<Boolean> SENSITIVE_VALUE_OVERFLOW = ThreadLocal.withInitial(() -> false);
    private static final ThreadLocal<SensitiveBrowserSessionRegistry> PERSISTENT_BROWSER_SENSITIVITY =
            ThreadLocal.withInitial(SensitiveBrowserSessionRegistry::new);
    private static final int SENSITIVE_VALUE_TRAVERSAL_LIMIT = 1000;
    private static final int SENSITIVE_VALUE_DEPTH_LIMIT = 20;
    private static final int SENSITIVE_VALUE_LIMIT = 128;
    private static final int SENSITIVE_VALUE_LENGTH_LIMIT = 512;
    private static final int NUMERIC_TOKEN_LIMIT = 256;
    private static final int NUMERIC_TOKEN_LENGTH_LIMIT = 128;
    private static final String SENSITIVE_BOUNDS_OMISSION =
            "[evidence omitted because sensitive-value bounds were exceeded]";

    private FailureTraceRedactor() {
    }

    static String redact(String value) {
        String redacted = value == null ? "" : value;
        redacted = AUTHORIZATION_PATTERN.matcher(redacted).replaceAll("$1********");
        redacted = COOKIE_PATTERN.matcher(redacted).replaceAll("$1$2********");
        redacted = URL_CREDENTIAL_PATTERN.matcher(redacted).replaceAll("$1********$2");
        redacted = SECRET_JSON_PATTERN.matcher(redacted).replaceAll("$1********$2");
        redacted = SECRET_ATTRIBUTE_PATTERN.matcher(redacted).replaceAll("$1********$2");
        return SECRET_ASSIGNMENT_PATTERN.matcher(redacted).replaceAll("$1$2********");
    }

    static String redactThrowableText(Throwable throwable, String value) {
        if (containsSensitiveThrowable(throwable)) {
            return "[provider error text omitted because submitted data may be sensitive]";
        }
        if (SENSITIVE_VALUE_OVERFLOW.get()) {
            return SENSITIVE_BOUNDS_OMISSION;
        }
        String redacted = redactSensitiveValues(value == null ? "" : value, EXACT_SENSITIVE_VALUES.get(),
                "[provider error text omitted because it may contain a sensitive storage value]");
        return redactSourceText(redacted);
    }

    static void registerSensitiveValue(String value) {
        if (value != null && !value.isEmpty()) {
            addSensitiveValue(EXACT_SENSITIVE_VALUES.get(), value);
        }
    }

    static void registerSensitiveSourceValue(String value) {
        if (value != null && !value.isEmpty()) {
            addSensitiveValue(SOURCE_SENSITIVE_VALUES.get(), value);
        }
    }

    private static void addSensitiveValue(Set<String> values, String value) {
        if (!addBoundedSensitiveValue(values, value)) {
            SENSITIVE_VALUE_OVERFLOW.set(true);
        }
    }

    private static boolean addBoundedSensitiveValue(Set<String> values, String value) {
        if (value.length() > SENSITIVE_VALUE_LENGTH_LIMIT) {
            return false;
        }
        List<String> additions = new ArrayList<>();
        additions.add(value);
        if ("-0.0".equals(value)) {
            additions.add("0.0");
        } else if ("0.0".equals(value)) {
            additions.add("-0.0");
        }
        for (String addition : additions) {
            if (!values.contains(addition) && values.size() >= SENSITIVE_VALUE_LIMIT) {
                return false;
            }
            values.add(addition);
        }
        return true;
    }

    static String redactSourceText(String value) {
        SensitiveBrowserSessionRegistry registry = PERSISTENT_BROWSER_SENSITIVITY.get();
        if (SENSITIVE_VALUE_OVERFLOW.get() || registry.currentOverflowed()) {
            return SENSITIVE_BOUNDS_OMISSION;
        }
        String redacted = redact(value);
        LinkedHashSet<String> sensitiveValues = new LinkedHashSet<>(SOURCE_SENSITIVE_VALUES.get());
        sensitiveValues.addAll(registry.currentValues());
        return redactSensitiveValues(redacted, sensitiveValues,
                "[source context omitted because it contains a sensitive credential]");
    }

    private static String redactSensitiveValues(String text, Set<String> sensitiveValues, String shortOmission) {
        LinkedHashSet<BigDecimal> numericValues = new LinkedHashSet<>();
        List<String> literalValues = new ArrayList<>();
        for (String sensitiveValue : sensitiveValues) {
            BigDecimal numeric = numericValue(sensitiveValue);
            if (numeric == null) {
                literalValues.add(sensitiveValue);
            } else {
                numericValues.add(normalizeNumericValue(numeric));
            }
        }
        String redacted = numericValues.isEmpty() ? text : redactNumericValues(text, numericValues);
        if (redacted == null) {
            return SENSITIVE_BOUNDS_OMISSION;
        }
        for (String sensitiveValue : literalValues) {
            Matcher matcher = sensitiveValuePattern(sensitiveValue).matcher(redacted);
            if (!matcher.find()) {
                continue;
            }
            if (sensitiveValue.length() < 4) {
                return shortOmission;
            }
            redacted = matcher.replaceAll("********");
        }
        return redacted;
    }

    private static String redactNumericValues(String text, Set<BigDecimal> sensitiveValues) {
        Matcher matcher = NUMERIC_TOKEN_PATTERN.matcher(text);
        StringBuilder redacted = new StringBuilder();
        int candidates = 0;
        while (matcher.find()) {
            if (++candidates > NUMERIC_TOKEN_LIMIT || matcher.group(1).length() > NUMERIC_TOKEN_LENGTH_LIMIT) {
                return null;
            }
            BigDecimal candidate = numericValue(matcher.group(1));
            if (candidate != null && sensitiveValues.contains(normalizeNumericValue(candidate))) {
                matcher.appendReplacement(redacted, "********");
            } else {
                matcher.appendReplacement(redacted, Matcher.quoteReplacement(matcher.group()));
            }
        }
        matcher.appendTail(redacted);
        return redacted.toString();
    }

    private static BigDecimal normalizeNumericValue(BigDecimal value) {
        return value.signum() == 0 ? BigDecimal.ZERO : value.stripTrailingZeros();
    }

    private static Pattern sensitiveValuePattern(String sensitiveValue) {
        if (sensitiveValue.length() < 4) {
            return Pattern.compile("(?<![\\p{Alnum}_])" + Pattern.quote(sensitiveValue)
                    + "(?![\\p{Alnum}_])");
        }
        return Pattern.compile(Pattern.quote(sensitiveValue));
    }

    private static BigDecimal numericValue(String value) {
        try {
            return new BigDecimal(value);
        } catch (NumberFormatException ignored) {
            return null;
        }
    }

    static void registerSensitiveValues(Object value) {
        try {
            registerSensitiveValues(value, Collections.newSetFromMap(new IdentityHashMap<>()),
                    new int[]{SENSITIVE_VALUE_TRAVERSAL_LIMIT}, 0);
        } catch (RuntimeException ignored) {
            // Redaction bookkeeping must never replace the provider exception being reported.
        }
    }

    private static void registerSensitiveValues(Object value, Set<Object> visited, int[] remaining, int depth) {
        if (value == null || remaining[0]-- <= 0 || depth > SENSITIVE_VALUE_DEPTH_LIMIT) {
            return;
        }
        if (value instanceof CharSequence text) {
            registerSensitiveValue(text.toString());
            return;
        }
        if (!visited.add(value)) {
            return;
        }
        try {
            registerCompositeSensitiveValue(value, visited, remaining, depth);
        } catch (RuntimeException ignored) {
            // Best effort only; callers must retain the original provider failure.
        }
    }

    private static void registerCompositeSensitiveValue(
            Object value, Set<Object> visited, int[] remaining, int depth) {
        if (value instanceof Map<?, ?> map) {
            for (Map.Entry<?, ?> entry : map.entrySet()) {
                registerSensitiveValues(entry.getKey(), visited, remaining, depth + 1);
                registerSensitiveValues(entry.getValue(), visited, remaining, depth + 1);
                if (remaining[0] <= 0) break;
            }
        } else if (value instanceof Iterable<?> iterable) {
            for (Object entry : iterable) {
                registerSensitiveValues(entry, visited, remaining, depth + 1);
                if (remaining[0] <= 0) break;
            }
        } else if (value.getClass().isArray()) {
            int length = Math.min(java.lang.reflect.Array.getLength(value), Math.max(0, remaining[0]));
            for (int index = 0; index < length; index++) {
                registerSensitiveValues(java.lang.reflect.Array.get(value, index), visited, remaining, depth + 1);
            }
        }
    }

    static void registerSensitiveThrowable(Throwable throwable) {
        if (throwable != null) {
            SENSITIVE_THROWABLES.get().add(throwable);
        }
    }

    static void suppressSensitiveBrowserArtifacts() {
        SUPPRESS_SENSITIVE_BROWSER_ARTIFACTS.set(true);
    }

    static boolean shouldSuppressSensitiveBrowserArtifacts() {
        return SUPPRESS_SENSITIVE_BROWSER_ARTIFACTS.get()
                || PERSISTENT_BROWSER_SENSITIVITY.get().currentIsSensitive();
    }

    static boolean shouldOmitSensitiveBrowserEvidence() {
        return SUPPRESS_SENSITIVE_BROWSER_ARTIFACTS.get()
                || PERSISTENT_BROWSER_SENSITIVITY.get().currentHasSensitiveEvidence();
    }

    static void activateBrowserEvidenceOwner(Object owner) {
        PERSISTENT_BROWSER_SENSITIVITY.get().activate(owner);
    }

    static void registerPersistentSensitiveBrowserState(Object owner, String channel, Object... values) {
        activateBrowserEvidenceOwner(owner);
        if (owner != null) {
            PERSISTENT_BROWSER_SENSITIVITY.get().current().put(channel, values);
        }
    }

    static void clearPersistentSensitiveBrowserState(Object owner, String channel) {
        SensitiveBrowserSessionRegistry registry = PERSISTENT_BROWSER_SENSITIVITY.get();
        registry.activate(owner);
        PersistentBrowserSensitivity state = registry.current();
        if (state != null) {
            state.retire(channel);
        }
    }

    static void clearPersistentSensitiveBrowserState(Object owner) {
        if (owner == null) {
            PERSISTENT_BROWSER_SENSITIVITY.remove();
        } else {
            PERSISTENT_BROWSER_SENSITIVITY.get().remove(owner);
        }
    }

    static boolean containsSensitiveThrowable(Throwable root) {
        if (root == null || SENSITIVE_THROWABLES.get().isEmpty()) {
            return false;
        }
        Set<Throwable> visited = Collections.newSetFromMap(new IdentityHashMap<>());
        ArrayDeque<Throwable> pending = new ArrayDeque<>();
        pending.add(root);
        int remaining = 100;
        while (!pending.isEmpty() && remaining-- > 0) {
            Throwable current = pending.removeFirst();
            if (!visited.add(current)) {
                continue;
            }
            if (SENSITIVE_THROWABLES.get().contains(current)) {
                return true;
            }
            enqueueThrowableLinks(current, pending);
        }
        return false;
    }

    private static void enqueueThrowableLinks(Throwable current, ArrayDeque<Throwable> pending) {
        try {
            if (current.getCause() != null) {
                pending.addLast(current.getCause());
            }
            for (Throwable suppressed : current.getSuppressed()) {
                if (suppressed != null) {
                    pending.addLast(suppressed);
                }
            }
        } catch (RuntimeException ignored) {
            // Throwable graph inspection is best-effort.
        }
    }

    static void clearSensitiveValues() {
        clearInvocationSensitiveValues();
        PERSISTENT_BROWSER_SENSITIVITY.remove();
    }

    static void clearInvocationSensitiveValues() {
        EXACT_SENSITIVE_VALUES.remove();
        SOURCE_SENSITIVE_VALUES.remove();
        SENSITIVE_THROWABLES.remove();
        SUPPRESS_SENSITIVE_BROWSER_ARTIFACTS.remove();
        SENSITIVE_VALUE_OVERFLOW.remove();
    }

    private static final class SensitiveBrowserSessionRegistry {
        private final List<PersistentBrowserSensitivity> sessions = new ArrayList<>();
        private WeakReference<Object> activeOwner = new WeakReference<>(null);

        private void activate(Object owner) {
            if (owner == null) return;
            sessions.removeIf(state -> state.owner() == null);
            activeOwner = new WeakReference<>(owner);
            if (sessions.stream().noneMatch(state -> state.owns(owner))) {
                sessions.add(new PersistentBrowserSensitivity(owner));
            }
        }

        private PersistentBrowserSensitivity current() {
            Object owner = activeOwner.get();
            return owner == null ? null : sessions.stream().filter(state -> state.owns(owner)).findFirst().orElse(null);
        }

        private Set<String> currentValues() {
            PersistentBrowserSensitivity current = current();
            return current == null ? new LinkedHashSet<>() : current.values();
        }

        private boolean currentIsSensitive() {
            PersistentBrowserSensitivity current = current();
            return current != null && current.isActive();
        }

        private boolean currentHasSensitiveEvidence() {
            PersistentBrowserSensitivity current = current();
            return current != null && (!current.values().isEmpty() || current.overflowed());
        }

        private boolean currentOverflowed() {
            PersistentBrowserSensitivity current = current();
            return current != null && current.overflowed();
        }

        @SuppressWarnings("PMD.CompareObjectsWithEquals")
        private void remove(Object owner) {
            sessions.removeIf(state -> state.owns(owner) || state.owner() == null);
            if (activeOwner.get() == owner) {
                activeOwner = new WeakReference<>(null);
            }
        }
    }

    private static final class PersistentBrowserSensitivity {
        private final WeakReference<Object> owner;
        private final Map<String, LinkedHashSet<String>> channels = new LinkedHashMap<>();
        private final Map<String, LinkedHashSet<String>> staleChannels = new LinkedHashMap<>();
        private final Set<String> activeOverflowChannels = new LinkedHashSet<>();
        private final Set<String> staleOverflowChannels = new LinkedHashSet<>();

        private PersistentBrowserSensitivity(Object owner) {
            this.owner = new WeakReference<>(owner);
        }

        private Object owner() {
            return owner.get();
        }

        @SuppressWarnings("PMD.CompareObjectsWithEquals")
        private boolean owns(Object candidate) {
            return candidate != null && owner.get() == candidate;
        }

        private void put(String channel, Object... submittedValues) {
            retire(channel);
            LinkedHashSet<String> values = new LinkedHashSet<>();
            boolean channelOverflowed = false;
            if (submittedValues != null) {
                for (Object submittedValue : submittedValues) {
                    if (submittedValue != null
                            && !addBoundedSensitiveValue(values, String.valueOf(submittedValue))) {
                        channelOverflowed = true;
                    }
                }
            }
            if (!values.isEmpty()) channels.put(channel, values);
            if (channelOverflowed) activeOverflowChannels.add(channel);
        }

        private void retire(String channel) {
            LinkedHashSet<String> values = channels.remove(channel);
            if (values != null && !values.isEmpty()) addHistoricalValues(channel, values);
            if (activeOverflowChannels.remove(channel)) staleOverflowChannels.add(channel);
        }

        private void addHistoricalValues(String channel, Set<String> values) {
            LinkedHashSet<String> history = staleChannels.computeIfAbsent(channel, ignored -> new LinkedHashSet<>());
            for (String value : values) {
                if (!addBoundedSensitiveValue(history, value)) {
                    staleOverflowChannels.add(channel);
                    break;
                }
            }
        }

        private boolean isActive() {
            return !channels.isEmpty() || !activeOverflowChannels.isEmpty();
        }

        private boolean overflowed() {
            return !activeOverflowChannels.isEmpty() || !staleOverflowChannels.isEmpty();
        }

        private Set<String> values() {
            Set<String> values = new LinkedHashSet<>();
            channels.values().forEach(values::addAll);
            staleChannels.values().forEach(values::addAll);
            return values;
        }
    }
}
