package com.shaft.gui.driver;

import com.shaft.gui.internal.aria.AriaNode;
import com.shaft.gui.internal.image.SecretScreenMask;
import com.shaft.gui.internal.locator.Role;
import com.shaft.gui.internal.locator.semantic.AmbiguousSemanticLocatorException;
import com.shaft.gui.internal.locator.semantic.SemanticElementEvidence;
import com.shaft.gui.internal.locator.semantic.SemanticLocatorResolution;
import com.shaft.gui.internal.locator.semantic.SemanticLocatorResolver;
import com.shaft.gui.internal.locator.semantic.SemanticLocatorStrategy;
import com.shaft.gui.internal.locator.semantic.SemanticMatchInspector;

import javax.annotation.Nullable;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;

/**
 * Public facade over internal semantic locator resolution, ARIA role mapping, and screen-secret
 * heuristics so {@code shaft-mcp} never imports {@code com.shaft.gui.internal.*}.
 */
public final class SemanticLocatorFacade {
    /** Public mirror of semantic locator strategy precedence. */
    public enum Strategy {
        ROLE,
        ACCESSIBLE_NAME,
        LABEL,
        TEXT,
        TEST_ID,
        ID,
        NAME,
        CSS,
        XPATH
    }

    /** Public accessible-name tree node matching the engine's internal {@code AriaNode}. */
    public record AriaElementNode(String role, String name, List<AriaElementNode> children) {
        public AriaElementNode {
            name = name == null ? "" : name;
            children = children == null ? List.of() : List.copyOf(children);
        }
    }

    /** Public evidence wrapper hiding {@link SemanticElementEvidence}. */
    public static final class EvidenceHandle {
        private final SemanticElementEvidence delegate;

        private EvidenceHandle(SemanticElementEvidence delegate) {
            this.delegate = Objects.requireNonNull(delegate, "delegate");
        }

        public static Builder builder() {
            return new Builder();
        }

        public String role() { return delegate.role(); }
        public String accessibleName() { return delegate.accessibleName(); }
        public String label() { return delegate.label(); }
        public String visibleText() { return delegate.visibleText(); }
        public String testId() { return delegate.testId(); }
        public String id() { return delegate.id(); }
        public String name() { return delegate.name(); }
        public String inspectionNotes() { return delegate.inspectionNotes(); }
        public boolean hasSemanticSignal() { return delegate.hasSemanticSignal(); }

        /** Fluent builder for semantic locator evidence. */
        public static final class Builder {
            private final SemanticElementEvidence.Builder inner = SemanticElementEvidence.builder();

            public Builder role(String role, String accessibleName, int count) {
                inner.role(role, accessibleName, count);
                return this;
            }

            public Builder accessibleName(String accessibleName, int count) {
                inner.accessibleName(accessibleName, count);
                return this;
            }

            public Builder label(String label, int count) {
                inner.label(label, count);
                return this;
            }

            public Builder testId(String testId, int count) {
                inner.testId(testId, count);
                return this;
            }

            public Builder id(String id, int count) {
                inner.id(id, count);
                return this;
            }

            public Builder name(String name, int count) {
                inner.name(name, count);
                return this;
            }

            public Builder css(String css, int count) {
                inner.css(css, count);
                return this;
            }

            public Builder xpath(String xpath, int count) {
                inner.xpath(xpath, count);
                return this;
            }

            public Builder inspectionNotes(String notes) {
                inner.inspectionNotes(notes);
                return this;
            }

            public EvidenceHandle build() {
                return new EvidenceHandle(inner.build());
            }
        }
    }

    /** Resolution details returned when semantic resolution succeeds cleanly. */
    public record ResolvedLocator(
            Strategy strategy,
            String expression,
            double confidence,
            int matchCount,
            boolean usedExplicitScope,
            boolean usedSemanticFallback,
            String locatorString) {
    }

    /** Ambiguity details returned when a preferred strategy matched multiple elements without scope. */
    public record AmbiguityDetails(
            Strategy strategy,
            String expression,
            int matchCount,
            String reason) {
    }

    /** Unified resolution outcome (resolved, ambiguous, or empty) using only public types. */
    public record Outcome(
            Optional<ResolvedLocator> resolution,
            Optional<AmbiguityDetails> ambiguity,
            String emptyReason,
            EvidenceHandle evidence) {

        public Outcome {
            resolution = resolution == null ? Optional.empty() : resolution;
            ambiguity = ambiguity == null ? Optional.empty() : ambiguity;
            emptyReason = emptyReason == null ? "" : emptyReason;
            if (evidence == null) {
                throw new NullPointerException("evidence");
            }
        }

        public boolean ambiguous() {
            return ambiguity.isPresent();
        }

        public Optional<String> preferredCaptureStrategy() {
            return resolution.map(r -> r.strategy().name().toUpperCase(Locale.ROOT));
        }
    }

    private SemanticLocatorFacade() {
        throw new IllegalStateException("Utility class");
    }

    /** Builds semantic evidence from an ARIA accessible-name forest. */
    public static EvidenceHandle evidenceFromAriaForest(
            List<AriaElementNode> forest, String role, String accessibleName) {
        List<AriaNode> internalForest = forest == null ? List.of() : forest.stream().map(SemanticLocatorFacade::toInternalNode).toList();
        return new EvidenceHandle(SemanticMatchInspector.fromAriaForest(internalForest, role, accessibleName));
    }

    /** Resolves pre-built semantic evidence with strict ambiguity enforcement. */
    public static Outcome resolve(EvidenceHandle evidence) {
        try {
            SemanticLocatorResolution r = SemanticLocatorResolver.resolve(evidence.delegate);
            return new Outcome(
                    Optional.of(new ResolvedLocator(
                            toPublicStrategy(r.strategy()),
                            r.expression(),
                            r.confidence(),
                            r.matchCount(),
                            r.usedExplicitScope(),
                            r.usedSemanticFallback(),
                            r.locator().toString())),
                    Optional.empty(),
                    "",
                    new EvidenceHandle(r.evidence()));
        } catch (AmbiguousSemanticLocatorException ambiguous) {
            return new Outcome(
                    Optional.empty(),
                    Optional.of(new AmbiguityDetails(
                            toPublicStrategy(ambiguous.strategy()),
                            ambiguous.expression(),
                            ambiguous.matchCount(),
                            ambiguous.getMessage())),
                    "",
                    evidence);
        } catch (IllegalArgumentException empty) {
            return new Outcome(Optional.empty(), Optional.empty(), empty.getMessage(), evidence);
        }
    }

    private static final Map<String, Role> ARIA_ROLES = Map.ofEntries(
            Map.entry("button", Role.BUTTON),
            Map.entry("link", Role.LINK),
            Map.entry("textbox", Role.TEXTBOX),
            Map.entry("checkbox", Role.CHECKBOX),
            Map.entry("radio", Role.RADIO),
            Map.entry("combobox", Role.COMBOBOX),
            Map.entry("heading", Role.HEADING),
            Map.entry("img", Role.IMAGE),
            Map.entry("image", Role.IMAGE),
            Map.entry("list", Role.LIST),
            Map.entry("listitem", Role.LISTITEM),
            Map.entry("table", Role.TABLE),
            Map.entry("grid", Role.TABLE),
            Map.entry("row", Role.TABLE_ROW),
            Map.entry("cell", Role.TABLE_CELL),
            Map.entry("gridcell", Role.TABLE_CELL),
            Map.entry("columnheader", Role.TABLE_COLUMNHEADER));

    /**
     * Maps a raw ARIA role string to the {@code com.shaft.gui.internal.locator.Role} enum constant
     * name, or returns {@code null} when no enum constant corresponds.
     */
    public static @Nullable String ariaRoleEnumName(@Nullable String rawRole) {
        if (rawRole == null) {
            return null;
        }
        Role mapped = ARIA_ROLES.get(rawRole.trim().toLowerCase(Locale.ROOT));
        return mapped == null ? null : mapped.name();
    }

    /** Returns {@code true} when a string should be treated as secret / masked in UI output. */
    public static boolean isMaskedSecret(@Nullable String value) {
        return SecretScreenMask.isSecret(value);
    }

    private static AriaNode toInternalNode(AriaElementNode node) {
        return new AriaNode(
                node.role(),
                node.name(),
                node.children().stream().map(SemanticLocatorFacade::toInternalNode).toList());
    }

    private static Strategy toPublicStrategy(SemanticLocatorStrategy strategy) {
        return Strategy.valueOf(strategy.name());
    }
}
