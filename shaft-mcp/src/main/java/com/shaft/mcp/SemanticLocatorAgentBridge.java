package com.shaft.mcp;

import com.shaft.capture.model.ElementSnapshot;
import com.shaft.capture.model.LocatorCandidate;
import com.shaft.gui.driver.SemanticLocatorFacade;

import java.util.EnumMap;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;

/**
 * Wires engine {@link SemanticLocatorFacade} into shaft-mcp agent locator context
 * (issue #5818 / parent #5457 / decoupled via #8360). Builds evidence from capture snapshots
 * (and optional aria forests), resolves with FR-1 precedence, and never silently picks an
 * ambiguous target — payloads retain evidence + confidence (FR-3).
 */
public final class SemanticLocatorAgentBridge {
    private SemanticLocatorAgentBridge() {
    }

    /**
     * Builds resolver evidence from a capture {@link ElementSnapshot} and its ranked
     * {@link LocatorCandidate} uniqueness counts.
     *
     * @param snapshot inspected element
     * @return evidence ready for {@link SemanticLocatorFacade#resolve}
     */
    public static SemanticLocatorFacade.EvidenceHandle evidenceFrom(ElementSnapshot snapshot) {
        return evidenceFrom(snapshot, "mcp-dom inspection");
    }

    /**
     * Builds resolver evidence with an inspection provenance note (e.g. aria snapshot seed).
     *
     * @param snapshot inspected element
     * @param notes inspection notes retained on the resolution (FR-3)
     * @return evidence ready for resolve
     */
    public static SemanticLocatorFacade.EvidenceHandle evidenceFrom(ElementSnapshot snapshot, String notes) {
        EnumMap<SemanticLocatorFacade.Strategy, LocatorCandidate> byStrategy =
                new EnumMap<>(SemanticLocatorFacade.Strategy.class);
        for (LocatorCandidate candidate : snapshot.locatorCandidates()) {
            toEngine(candidate.strategy()).ifPresent(strategy ->
                    byStrategy.putIfAbsent(strategy, candidate));
        }
        SemanticLocatorFacade.EvidenceHandle.Builder builder = SemanticLocatorFacade.EvidenceHandle.builder()
                .inspectionNotes(notes == null ? "" : notes);

        LocatorCandidate role = byStrategy.get(SemanticLocatorFacade.Strategy.ROLE);
        if (role != null && role.expression().contains(":")) {
            int colon = role.expression().indexOf(':');
            String roleName = role.expression().substring(0, colon);
            String accessible = role.expression().substring(colon + 1);
            builder.role(roleName, accessible, role.uniquenessCount());
        } else if (!snapshot.role().isBlank() && !snapshot.accessibleName().isBlank()) {
            builder.role(snapshot.role(), snapshot.accessibleName(),
                    countOrDefault(byStrategy, SemanticLocatorFacade.Strategy.ROLE, 1));
        }

        putAccessible(builder, snapshot, byStrategy);
        putLabel(builder, snapshot, byStrategy);
        putTestId(builder, snapshot, byStrategy);
        putId(builder, snapshot, byStrategy);
        putName(builder, snapshot, byStrategy);
        putStructural(builder, byStrategy);
        return builder.build();
    }

    /**
     * Seeds evidence from an aria-accessible-name forest when role+name are known.
     *
     * @param forest aria forest nodes
     * @param role target role
     * @param accessibleName target accessible name
     * @return evidence from the forest
     */
    public static SemanticLocatorFacade.EvidenceHandle evidenceFromAriaForest(
            List<SemanticLocatorFacade.AriaElementNode> forest, String role, String accessibleName) {
        return SemanticLocatorFacade.evidenceFromAriaForest(forest, role, accessibleName);
    }

    /**
     * Resolves FR-1 locator context for an element. Ambiguity is returned as a failed
     * outcome (never a silent arbitrary pick — SC-2).
     *
     * @param snapshot inspected element
     * @return resolution outcome
     */
    public static SemanticLocatorFacade.Outcome resolve(ElementSnapshot snapshot) {
        return resolve(evidenceFrom(snapshot));
    }

    /**
     * Resolves pre-built evidence (e.g. aria-seeded).
     *
     * @param evidence inspected evidence
     * @return resolution outcome
     */
    public static SemanticLocatorFacade.Outcome resolve(SemanticLocatorFacade.EvidenceHandle evidence) {
        return SemanticLocatorFacade.resolve(evidence);
    }

    /**
     * MCP payload fields for agent context (strategy, confidence, evidence, ambiguity).
     *
     * @param outcome resolve outcome
     * @return JSON-friendly map
     */
    public static Map<String, Object> toPayload(SemanticLocatorFacade.Outcome outcome) {
        Map<String, Object> payload = new LinkedHashMap<>();
        payload.put("ambiguous", outcome.ambiguous());
        payload.put("resolved", outcome.resolution().isPresent());
        outcome.resolution().ifPresent(resolution -> {
            payload.put("strategy", resolution.strategy().name());
            payload.put("expression", resolution.expression());
            payload.put("confidence", resolution.confidence());
            payload.put("matchCount", resolution.matchCount());
            payload.put("usedExplicitScope", resolution.usedExplicitScope());
            payload.put("usedSemanticFallback", resolution.usedSemanticFallback());
            payload.put("locator", resolution.locatorString());
        });
        outcome.ambiguity().ifPresent(ex -> {
            payload.put("strategy", ex.strategy().name());
            payload.put("expression", ex.expression());
            payload.put("matchCount", ex.matchCount());
            payload.put("confidence", 0.0);
            payload.put("reason", ex.reason());
        });
        if (outcome.resolution().isEmpty() && outcome.ambiguity().isEmpty()) {
            payload.put("reason", outcome.emptyReason());
            payload.put("confidence", 0.0);
        }
        SemanticLocatorFacade.EvidenceHandle evidence = outcome.evidence();
        Map<String, Object> evidenceMap = new LinkedHashMap<>();
        evidenceMap.put("role", evidence.role());
        evidenceMap.put("accessibleName", evidence.accessibleName());
        evidenceMap.put("label", evidence.label());
        evidenceMap.put("visibleText", evidence.visibleText());
        evidenceMap.put("testId", evidence.testId());
        evidenceMap.put("id", evidence.id());
        evidenceMap.put("name", evidence.name());
        evidenceMap.put("inspectionNotes", evidence.inspectionNotes());
        evidenceMap.put("hasSemanticSignal", evidence.hasSemanticSignal());
        payload.put("evidence", evidenceMap);
        return Map.copyOf(payload);
    }

    private static void putAccessible(
            SemanticLocatorFacade.EvidenceHandle.Builder builder,
            ElementSnapshot snapshot,
            EnumMap<SemanticLocatorFacade.Strategy, LocatorCandidate> byStrategy) {
        LocatorCandidate candidate = byStrategy.get(SemanticLocatorFacade.Strategy.ACCESSIBLE_NAME);
        String name = candidate != null ? candidate.expression() : snapshot.accessibleName();
        if (!name.isBlank()) {
            builder.accessibleName(name, countOrDefault(byStrategy, SemanticLocatorFacade.Strategy.ACCESSIBLE_NAME,
                    candidate != null ? candidate.uniquenessCount() : 1));
        }
    }

    private static void putLabel(
            SemanticLocatorFacade.EvidenceHandle.Builder builder,
            ElementSnapshot snapshot,
            EnumMap<SemanticLocatorFacade.Strategy, LocatorCandidate> byStrategy) {
        LocatorCandidate candidate = byStrategy.get(SemanticLocatorFacade.Strategy.LABEL);
        String label = candidate != null ? candidate.expression() : snapshot.label();
        if (!label.isBlank()) {
            builder.label(label, countOrDefault(byStrategy, SemanticLocatorFacade.Strategy.LABEL,
                    candidate != null ? candidate.uniquenessCount() : 1));
        }
    }

    private static void putTestId(
            SemanticLocatorFacade.EvidenceHandle.Builder builder,
            ElementSnapshot snapshot,
            EnumMap<SemanticLocatorFacade.Strategy, LocatorCandidate> byStrategy) {
        LocatorCandidate candidate = byStrategy.get(SemanticLocatorFacade.Strategy.TEST_ID);
        if (candidate != null) {
            builder.testId(extractTestId(candidate.expression()), candidate.uniquenessCount());
            return;
        }
        for (String key : List.of("data-testid", "data-test", "data-qa")) {
            String value = snapshot.normalizedAttributes().getOrDefault(key, "");
            if (!value.isBlank()) {
                builder.testId(value, 1);
                return;
            }
        }
    }

    private static void putId(
            SemanticLocatorFacade.EvidenceHandle.Builder builder,
            ElementSnapshot snapshot,
            EnumMap<SemanticLocatorFacade.Strategy, LocatorCandidate> byStrategy) {
        LocatorCandidate candidate = byStrategy.get(SemanticLocatorFacade.Strategy.ID);
        String id = candidate != null ? candidate.expression()
                : snapshot.normalizedAttributes().getOrDefault("id", "");
        if (!id.isBlank()) {
            builder.id(id, countOrDefault(byStrategy, SemanticLocatorFacade.Strategy.ID,
                    candidate != null ? candidate.uniquenessCount() : 1));
        }
    }

    private static void putName(
            SemanticLocatorFacade.EvidenceHandle.Builder builder,
            ElementSnapshot snapshot,
            EnumMap<SemanticLocatorFacade.Strategy, LocatorCandidate> byStrategy) {
        LocatorCandidate candidate = byStrategy.get(SemanticLocatorFacade.Strategy.NAME);
        String name = candidate != null ? candidate.expression()
                : snapshot.normalizedAttributes().getOrDefault("name", "");
        if (!name.isBlank()) {
            builder.name(name, countOrDefault(byStrategy, SemanticLocatorFacade.Strategy.NAME,
                    candidate != null ? candidate.uniquenessCount() : 1));
        }
    }

    private static void putStructural(
            SemanticLocatorFacade.EvidenceHandle.Builder builder,
            EnumMap<SemanticLocatorFacade.Strategy, LocatorCandidate> byStrategy) {
        LocatorCandidate css = byStrategy.get(SemanticLocatorFacade.Strategy.CSS);
        if (css != null && !css.expression().isBlank()) {
            builder.css(css.expression(), css.uniquenessCount());
        }
        LocatorCandidate xpath = byStrategy.get(SemanticLocatorFacade.Strategy.XPATH);
        if (xpath != null && !xpath.expression().isBlank()) {
            builder.xpath(xpath.expression(), xpath.uniquenessCount());
        }
    }

    private static int countOrDefault(
            EnumMap<SemanticLocatorFacade.Strategy, LocatorCandidate> byStrategy,
            SemanticLocatorFacade.Strategy strategy,
            int fallback) {
        LocatorCandidate candidate = byStrategy.get(strategy);
        return candidate != null ? candidate.uniquenessCount() : fallback;
    }

    private static String extractTestId(String expression) {
        String value = expression == null ? "" : expression.trim();
        int eq = value.indexOf("=\"");
        if (eq >= 0 && value.endsWith("\"]")) {
            return value.substring(eq + 2, value.length() - 2);
        }
        return value;
    }

    private static Optional<SemanticLocatorFacade.Strategy> toEngine(LocatorCandidate.LocatorStrategy strategy) {
        if (strategy == null) {
            return Optional.empty();
        }
        return switch (strategy) {
            case ROLE -> Optional.of(SemanticLocatorFacade.Strategy.ROLE);
            case ACCESSIBLE_NAME -> Optional.of(SemanticLocatorFacade.Strategy.ACCESSIBLE_NAME);
            case LABEL -> Optional.of(SemanticLocatorFacade.Strategy.LABEL);
            case TEST_ID -> Optional.of(SemanticLocatorFacade.Strategy.TEST_ID);
            case ID -> Optional.of(SemanticLocatorFacade.Strategy.ID);
            case NAME -> Optional.of(SemanticLocatorFacade.Strategy.NAME);
            case CSS -> Optional.of(SemanticLocatorFacade.Strategy.CSS);
            case XPATH -> Optional.of(SemanticLocatorFacade.Strategy.XPATH);
        };
    }
}
