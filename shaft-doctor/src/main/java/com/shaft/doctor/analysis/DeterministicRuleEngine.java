package com.shaft.doctor.analysis;

import com.shaft.doctor.internal.DoctorHashing;
import com.shaft.doctor.model.CauseCategory;
import com.shaft.doctor.model.Confidence;
import com.shaft.doctor.model.Diagnosis;
import com.shaft.doctor.model.EvidenceBundle;
import com.shaft.doctor.model.EvidenceCategory;
import com.shaft.doctor.model.EvidenceItem;
import com.shaft.doctor.model.Finding;
import com.shaft.doctor.model.RankedCause;
import com.shaft.doctor.model.Remediation;

import java.nio.charset.StandardCharsets;
import java.nio.file.Path;
import java.util.ArrayList;
import java.util.Comparator;
import java.util.EnumSet;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.function.Predicate;

/**
 * Ordered explainable rules for common SHAFT failure categories.
 *
 * <p>Optional project Allure {@code categories.json} / {@code shaft-patterns.json} rules load
 * <em>on top of</em> the immutable built-in list (issue #5970 / S3-04). Project files cannot
 * remove built-ins; invalid regex fails closed.</p>
 */
public final class DeterministicRuleEngine {
    private static final Set<String> FAILURE_STATUSES = Set.of("failed", "broken");
    private static final Set<String> NON_FINAL_ISSUE_STATUSES = Set.of("failed", "broken", "skipped");
    /** Immutable production defaults — never rewritten by project files (FR-003). */
    private static final List<Rule> BUILTIN_RULES = List.of(
            rule("infrastructure-driver-startup", CauseCategory.ENVIRONMENT_CONFIGURATION, Confidence.HIGH,
                    text -> containsAny(text, "sessionnotcreatedexception", "session not created",
                            "unable to obtain driver", "this version of chromedriver",
                            "driver executable", "browser failed to start", "could not start a new session"),
                    "Driver or browser startup failed",
                    "Align browser, driver, and runtime configuration, then retry a minimal session."),
            rule("infrastructure-remote-mobile", CauseCategory.INFRASTRUCTURE, Confidence.HIGH,
                    text -> containsAny(text, "appium", "remote grid", "selenium grid",
                            "connection refused", "unknown host", "dns", "socketexception",
                            "connectexception", "gateway timeout", "service unavailable"),
                    "Remote automation infrastructure failed",
                    "Verify the Grid or Appium endpoint, network reachability, capacity, and service health."),
            rule("infrastructure-host-resource", CauseCategory.INFRASTRUCTURE, Confidence.HIGH,
                    text -> containsAny(text, "no space left on device", "too many open files",
                            "outofmemoryerror", "cannot allocate memory", "accessdeniedexception",
                            "permission denied", "read-only file system", "filesystemexception"),
                    "Host resource or filesystem failure",
                    "Restore disk, memory, file-handle, and permission capacity before rerunning."),
            rule("mobile-aut-crash", CauseCategory.PRODUCT, Confidence.HIGH,
                    DeterministicRuleEngine::matchesMobileAutCrash,
                    "Mobile application under test crashed or exited foreground",
                    "Inspect the captured AndroidRuntime fatal logcat lines, foreground package/activity, and AUT stack trace before adjusting test locators or timeouts."),
            rule("locator-not-found", CauseCategory.LOCATOR, Confidence.HIGH,
                    text -> containsAny(text, "nosuchelementexception", "no such element",
                            "unable to locate element", "element could not be found"),
                    "Locator did not resolve an element",
                    "Inspect the cited locator against the failing page state and update it only after confirming the intended element."),
            rule("locator-duplicate", CauseCategory.LOCATOR, Confidence.HIGH,
                    text -> containsAny(text, "strict mode violation", "more than one element",
                            "multiple elements", "duplicate match", "expected 1 matching element"),
                    "Locator resolved multiple elements",
                    "Make the locator uniquely identify the intended element and add a uniqueness assertion."),
            rule("locator-stale", CauseCategory.LOCATOR, Confidence.MEDIUM,
                    text -> containsAny(text, "staleelementreferenceexception", "stale element reference",
                            "element is no longer attached"),
                    "Element reference became stale",
                    "Re-resolve the element after the DOM transition and wait for the stable post-transition state."),
            rule("locator-interaction", CauseCategory.LOCATOR, Confidence.HIGH,
                    text -> containsAny(text, "elementclickinterceptedexception", "elementnotinteractableexception",
                            "not interactable", "other element would receive", "element is obscured",
                            "element is hidden", "not clickable at point", "covered by"),
                    "Element was hidden, covered, or not interactable",
                    "Capture the blocking page state, wait for interactability, and avoid bypassing the user-visible condition."),
            rule("locator-context", CauseCategory.LOCATOR, Confidence.HIGH,
                    text -> containsAny(text, "nosuchframeexception", "no such frame",
                            "nosuchwindowexception", "no such window", "target frame detached",
                            "wrong frame", "wrong window"),
                    "Browser frame or window context was incorrect",
                    "Re-establish the intended window and frame context immediately before locating the element."),
            rule("data-mismatch", CauseCategory.DATA, Confidence.HIGH,
                    text -> containsAny(text, "test data mismatch", "dataset mismatch", "csv mismatch",
                            "json data mismatch", "data provider", "missing test data",
                            "invalid test data", "fixture data"),
                    "Test data did not match the scenario",
                    "Validate the cited dataset, parameter mapping, and environment-specific data prerequisites."),
            rule("assertion-mismatch", CauseCategory.TEST, Confidence.HIGH,
                    text -> containsAny(text, "assertionerror", "expected:", "expected [",
                            "expected <", "but was", "but found", "comparisonfailure",
                            "assertion failed"),
                    "Assertion expected and actual values differed",
                    "Confirm the requirement and assertion scope, then correct the test expectation or report a product defect with cited evidence."),
            rule("timing-timeout", CauseCategory.TIMING_SYNCHRONIZATION, Confidence.MEDIUM,
                    text -> containsAny(text, "timeoutexception", "timed out", "timeout waiting",
                            "condition failed to be met", "wait timed out", "element never became"),
                    "A wait or operation timed out",
                    "Wait on the specific observable readiness condition and record timing evidence before increasing timeouts."),
            rule("test-fixture", CauseCategory.TEST, Confidence.HIGH,
                    text -> containsAny(text, "beforemethod", "beforeclass", "beforesuite",
                            "aftermethod", "afterclass", "aftersuite", "setup failed",
                            "teardown failed", "cleanup failed"),
                    "Test setup or cleanup failed",
                    "Isolate the failing fixture, make cleanup idempotent, and preserve the original test failure when teardown also fails."),
            rule("test-parallel-race", CauseCategory.TEST, Confidence.MEDIUM,
                    text -> containsAny(text, "concurrentmodificationexception", "race condition",
                            "shared state", "threadlocal", "already quit", "session id is null",
                            "parallel execution", "intermittent null"),
                    "Parallel shared state is a likely contributor",
                    "Move mutable state to method-local or thread-owned storage and clear lifecycle state after each test."),
            rule("product-http-server", CauseCategory.PRODUCT, Confidence.MEDIUM,
                    text -> containsAny(text, "http 500", "status code 500", "internal server error",
                            "bad gateway", "application error", "product defect", "server-side error"),
                    "The application under test reported a server-side failure",
                    "Correlate the failing request with application logs and reproduce outside the test harness before assigning ownership."),
            rule("mobile-emulator-anr-crash", CauseCategory.INFRASTRUCTURE, Confidence.HIGH,
                    text -> containsAny(text, "application not responding", "adb server", "uiautomator2",
                            "xcuitest", "signing failed", "provisioning profile", "hittable=false",
                            "instrumented crash", "avd", "simctl"),
                    "Mobile runtime, emulator, or app signing failure occurred",
                    "Check `shaft-cli doctor env` for ADB/simctl/signing readiness and verify mobile element hittability before interacting."),
            rule("api-rate-limit-tls-schema", CauseCategory.PRODUCT, Confidence.HIGH,
                    text -> containsAny(text, "http 429", "too many requests", "pkix path building failed",
                            "sslhandshakeexception", "json schema validation", "openapi validation",
                            "graphql error", "status code 502", "status code 503"),
                    "API rate-limit, TLS certificate, or contract schema violation detected",
                    "Check API rate limits, truststore/TLS certificates, and validate response payloads against the updated schema."),
            rule("db-sql-deadlock-schema", CauseCategory.DATA, Confidence.HIGH,
                    text -> containsAny(text, "deadlock found", "sqlsyntaxerrorexception", "relation does not exist",
                            "unknown column", "connection pool", "hikaripool", "constraint violation",
                            "jdbc"),
                    "Database schema, deadlock, or connection pool fault detected",
                    "Inspect schema drift with `shaft-cli db schema` and wrap parameterized write fixtures in clean rollback transactions."),
            rule("cli-ssh-permission", CauseCategory.ENVIRONMENT_CONFIGURATION, Confidence.HIGH,
                    text -> containsAny(text, "jsch", "auth fail", "channel is not opened",
                            "exit code 127", "command not found", "exec failed", "broken pipe"),
                    "CLI, SSH, or workspace command execution failed",
                    "Verify tool PATH binaries, SSH key permissions/credentials, and bounded workspace paths."),
            rule("desktop-dpi-a11y", CauseCategory.ENVIRONMENT_CONFIGURATION, Confidence.MEDIUM,
                    text -> containsAny(text, "no x11 display", "xvfb", "at-spi2", "winappdriver",
                            "ui automation", "dpi scaling", "tesseract", "sikulix"),
                    "Desktop display server, accessibility bridge, or DPI configuration fault",
                    "Ensure Xvfb is started for headless Linux runs (`--headless`) or verify native OS UIA/Mac2 accessibility permissions.")
    );

    private final List<Rule> rules;
    private final List<String> projectLoadErrors;

    /**
     * Creates an engine that uses only the immutable built-in rules.
     */
    public DeterministicRuleEngine() {
        this(List.of(), List.of());
    }

    /**
     * Creates an engine with optional compiled project rules prepended to built-ins.
     *
     * @param projectRules additive project rules (never remove built-ins)
     * @param projectLoadErrors fail-closed load errors to surface as observations
     */
    public DeterministicRuleEngine(
            List<ProjectPatternRuleLoader.CompiledProjectRule> projectRules,
            List<String> projectLoadErrors) {
        List<Rule> effective = new ArrayList<>();
        if (projectRules != null) {
            for (ProjectPatternRuleLoader.CompiledProjectRule project : projectRules) {
                if (project == null) {
                    continue;
                }
                effective.add(toRule(project));
            }
        }
        effective.addAll(BUILTIN_RULES);
        this.rules = List.copyOf(effective);
        this.projectLoadErrors = projectLoadErrors == null ? List.of() : List.copyOf(projectLoadErrors);
    }

    /**
     * Loads optional project rule files on top of built-ins.
     *
     * @param files categories.json / shaft-patterns.json paths
     * @return engine with project rules prepended
     */
    public static DeterministicRuleEngine withProjectRuleFiles(List<Path> files) {
        ProjectPatternRuleLoader.LoadResult loaded = ProjectPatternRuleLoader.load(files);
        return new DeterministicRuleEngine(loaded.rules(), loaded.errors());
    }

    /**
     * Returns this engine when no project files exist; otherwise a new engine with those files.
     *
     * @param inputPaths Doctor analysis input paths
     * @return engine honoring optional project categories/patterns
     */
    public DeterministicRuleEngine withDiscoveredProjectRules(List<Path> inputPaths) {
        List<Path> files = ProjectPatternRuleLoader.discover(inputPaths);
        if (files.isEmpty()) {
            return this;
        }
        return withProjectRuleFiles(files);
    }

    /**
     * Diagnoses one current bundle with optional historical bundles.
     *
     * @param bundle current evidence
     * @param history older evidence bundles
     * @return deterministic diagnosis
     */
    public Diagnosis diagnose(EvidenceBundle bundle, List<EvidenceBundle> history) {
        List<EvidenceItem> allure = bundle.evidence().stream()
                .filter(item -> item.category() == EvidenceCategory.ALLURE_RESULT)
                .toList();
        List<EvidenceItem> validAllure = allure.stream()
                .filter(item -> !"true".equals(item.attributes().get("invalid")))
                .toList();
        List<EvidenceItem> failures = validAllure.stream()
                .filter(item -> FAILURE_STATUSES.contains(item.attributes().get("status")))
                .toList();
        List<EvidenceItem> supplemental = bundle.evidence().stream()
                .filter(item -> item.category() == EvidenceCategory.SHAFT_LOG
                        || item.category() == EvidenceCategory.EXCEPTION_CHAIN)
                .toList();
        List<Finding> findings = new ArrayList<>();
        List<Remediation> remediations = new ArrayList<>();
        List<String> missingEvidence = new ArrayList<>();
        addProjectLoadErrorFindings(findings);
        int minimumResults = integer(bundle.metadata().get("minimumAllureResultCount"), 1);

        if (validAllure.size() < minimumResults) {
            List<String> ids = allure.stream().map(EvidenceItem::id).toList();
            findings.add(finding("empty-allure", Finding.Kind.OBSERVATION,
                    CauseCategory.ENVIRONMENT_CONFIGURATION, Finding.Severity.ERROR,
                    "The Allure result set is empty or smaller than expected",
                    validAllure.isEmpty() && allure.isEmpty()
                            ? "The supplied evidence contained no populated *-result.json files."
                            : "Doctor found " + validAllure.size() + " valid result(s), below the explicit minimum of "
                                    + minimumResults + ".",
                    "allure-completeness", ids));
            remediations.add(remediation("collect-allure", "Collect populated Allure results",
                    "Run the intended tests, verify that *-result.json files are populated, and analyze the result directory again.",
                    findings, ids));
            missingEvidence.add("At least one valid populated Allure test result.");
            return diagnosis(CauseCategory.ENVIRONMENT_CONFIGURATION, List.of(), Confidence.HIGH,
                    "Test execution evidence is incomplete; success cannot be inferred.",
                    "The completeness rule runs before failure classification and found no valid Allure result.",
                    findings, remediations, missingEvidence);
        }

        addAttemptObservations(failures, findings);
        RetrySummary retry = addRetryFindings(validAllure, findings, remediations);
        addConfigFailurePolicyFindings(bundle, validAllure, failures, findings, remediations);
        addHistoricalSignatureFinding(failures, bundle, history, findings);
        addAccessibilityFindings(bundle, findings);

        List<RuleMatch> matches = new ArrayList<>();
        for (Rule rule : rules) {
            List<EvidenceItem> matched = failures.stream()
                    .filter(item -> rule.matcher().test(item))
                    .toList();
            if (matched.isEmpty()) {
                matched = supplemental.stream()
                        .filter(item -> rule.matcher().test(item))
                        .toList();
            }
            if (!matched.isEmpty()) {
                matched = linkFailuresToSupplementalAutCrash(rule, matched, failures);
                matches.add(new RuleMatch(rule, matched));
                findings.add(finding(rule.id(), Finding.Kind.INFERENCE, rule.category(),
                        Finding.Severity.ERROR, rule.title(),
                        "Rule " + rule.id() + " matched sanitized failure text in "
                                + matched.size() + " cited evidence item(s).",
                        rule.id(), matched.stream().map(EvidenceItem::id).toList()));
                remediations.add(new Remediation(
                        "r-" + rule.id(), rule.title(), rule.action(),
                        List.of("f-" + stableSuffix(rule.id())),
                        matched.stream().map(EvidenceItem::id).toList()));
            }
        }

        if (failures.isEmpty()) {
            if (retry.hiddenFailure()) {
                return diagnosis(CauseCategory.TIMING_SYNCHRONIZATION,
                        List.of(), Confidence.MEDIUM,
                        "The final result is green, but earlier failed or broken attempts show flake evidence.",
                        "Retry correlation found a non-final failure followed by a passed final attempt.",
                        findings, remediations,
                        List.of("A non-retried reproduction or additional timing and state evidence."));
            }
            return diagnosis(CauseCategory.UNKNOWN, List.of(), Confidence.UNKNOWN,
                    "No failed or broken Allure attempt was present to diagnose.",
                    "Doctor does not infer a root cause from passed-only evidence.",
                    findings, remediations,
                    List.of("A failed or broken attempt with exception and action history evidence."));
        }

        if (matches.isEmpty()) {
            List<String> ids = failures.stream().map(EvidenceItem::id).toList();
            findings.add(finding("unknown-signature", Finding.Kind.INFERENCE,
                    CauseCategory.UNKNOWN, Finding.Severity.WARNING,
                    "Failure signature did not match a deterministic rule",
                    "The failure is retained as unknown rather than assigning an unsupported root cause.",
                    "unknown-fallback", ids));
            remediations.add(remediation("collect-context", "Collect missing diagnostic context",
                    "Add the SHAFT action history, full exception chain, environment metadata, and an approved page snapshot if relevant.",
                    findings, ids));
            missingEvidence.add("A recognized failure signature or additional contextual evidence.");
            return diagnosis(CauseCategory.UNKNOWN, List.of(), Confidence.UNKNOWN,
                    "The available evidence is insufficient for a supported root-cause classification.",
                    "No ordered rule matched the sanitized failed or broken attempts.",
                    findings, remediations, missingEvidence);
        }

        Set<CauseCategory> highConfidenceCategories = EnumSet.noneOf(CauseCategory.class);
        matches.stream()
                .map(RuleMatch::rule)
                .filter(rule -> rule.confidence() == Confidence.HIGH)
                .map(Rule::category)
                .forEach(highConfidenceCategories::add);
        if (highConfidenceCategories.size() > 1 && matchesAreDisjoint(matches)) {
            List<String> ids = matches.stream()
                    .flatMap(match -> match.evidence().stream())
                    .map(EvidenceItem::id)
                    .distinct()
                    .sorted()
                    .toList();
            findings.add(finding("contradictory-causes", Finding.Kind.INFERENCE,
                    CauseCategory.UNKNOWN, Finding.Severity.WARNING,
                    "Independent evidence supports multiple primary causes",
                    "Doctor will not select one high-confidence cause across disjoint failing attempts.",
                    "contradictory-evidence", ids));
            missingEvidence.add("Run-level ownership or isolation that identifies which failing attempt is primary.");
            return diagnosis(CauseCategory.UNKNOWN, highConfidenceCategories.stream().sorted().toList(),
                    Confidence.LOW,
                    "The run contains contradictory high-confidence cause evidence.",
                    "Multiple high-confidence rules matched disjoint evidence, so deterministic precedence was not used to claim one root cause.",
                    findings, remediations, missingEvidence, buildRankedCauses(matches));
        }

        Rule primary = matches.getFirst().rule();
        List<CauseCategory> contributors = matches.stream()
                .map(match -> match.rule().category())
                .filter(category -> category != primary.category())
                .distinct()
                .toList();
        if ("locator-stale".equals(primary.id()) && !contributors.contains(CauseCategory.TIMING_SYNCHRONIZATION)) {
            contributors = append(contributors, CauseCategory.TIMING_SYNCHRONIZATION);
        }
        if (retry.hiddenFailure() && primary.category() != CauseCategory.TIMING_SYNCHRONIZATION
                && !contributors.contains(CauseCategory.TIMING_SYNCHRONIZATION)) {
            contributors = append(contributors, CauseCategory.TIMING_SYNCHRONIZATION);
        }
        return diagnosis(primary.category(), contributors, primary.confidence(),
                primary.title() + ".",
                "The first matching rule in stable precedence order was " + primary.id()
                        + "; later matches are reported as contributing causes.",
                findings, remediations, missingEvidence, buildRankedCauses(matches));
    }

    private static void addAttemptObservations(List<EvidenceItem> failures, List<Finding> findings) {
        for (EvidenceItem failure : failures) {
            String name = failure.attributes().getOrDefault("name", "unknown test");
            String message = failure.attributes().getOrDefault(
                    "failureMessage", "No failure message was recorded.");
            findings.add(finding("attempt-" + failure.id(), Finding.Kind.OBSERVATION,
                    CauseCategory.UNKNOWN, Finding.Severity.ERROR,
                    "Failed or broken test attempt",
                    name + ": " + message,
                    "allure-attempt-observation", List.of(failure.id())));
        }
    }

    private static RetrySummary addRetryFindings(
            List<EvidenceItem> attempts,
            List<Finding> findings,
            List<Remediation> remediations) {
        Map<String, List<EvidenceItem>> groups = new LinkedHashMap<>();
        for (EvidenceItem attempt : attempts) {
            String key = attempt.attributes().getOrDefault(
                    "historyId", attempt.attributes().getOrDefault("name", attempt.id()));
            groups.computeIfAbsent(key, ignored -> new ArrayList<>()).add(attempt);
        }
        boolean hiddenFailure = false;
        for (List<EvidenceItem> group : groups.values()) {
            group.sort(Comparator
                    .comparingLong(DeterministicRuleEngine::start)
                    .thenComparing(EvidenceItem::id));
            EvidenceItem last = group.getLast();
            boolean priorFailure = group.subList(0, Math.max(0, group.size() - 1)).stream()
                    .anyMatch(item -> NON_FINAL_ISSUE_STATUSES.contains(item.attributes().get("status")));
            if (group.size() > 1 && priorFailure && "passed".equals(last.attributes().get("status"))) {
                hiddenFailure = true;
                List<String> ids = group.stream().map(EvidenceItem::id).toList();
                Finding finding = finding("retry-" + last.id(), Finding.Kind.OBSERVATION,
                        CauseCategory.TIMING_SYNCHRONIZATION, Finding.Severity.WARNING,
                        "A retry hid an earlier failed or broken attempt",
                        "The final attempt passed, but Doctor retained and inspected all non-final attempts.",
                        "retry-correlation", ids);
                findings.add(finding);
                remediations.add(new Remediation(
                        "r-retry-" + stableSuffix(last.id()),
                        "Investigate retry-only failure",
                        "Reproduce without retries and compare timing, state isolation, and environment evidence across attempts.",
                        List.of(finding.id()), ids));
            }
        }
        return new RetrySummary(hiddenFailure);
    }

    private static void addConfigFailurePolicyFindings(
            EvidenceBundle bundle,
            List<EvidenceItem> validAllure,
            List<EvidenceItem> failures,
            List<Finding> findings,
            List<Remediation> remediations) {
        List<EvidenceItem> skipped = validAllure.stream()
                .filter(item -> "skipped".equals(item.attributes().get("status")))
                .toList();
        if (skipped.size() < 2 || hasConfigFailurePolicyContinue(bundle)) {
            return;
        }
        if (!isBeforeMethodCascade(failures, skipped)) {
            return;
        }
        List<String> citedIds = collectConfigFailureIds(failures, skipped);
        Finding configFinding = finding("testng-config-failure-policy", Finding.Kind.OBSERVATION,
                CauseCategory.ENVIRONMENT_CONFIGURATION, Finding.Severity.WARNING,
                "TestNG skipped remaining methods after @BeforeMethod failure without configfailurepolicy=continue",
                "Found " + skipped.size() + " skipped result(s) cascading from a configuration failure while "
                        + "configfailurepolicy=continue was not configured. Under TestNG's default "
                        + "configFailurePolicy=skip, @BeforeMethod(alwaysRun = true) still executes setup on "
                        + "remaining tests before skipping them (#8291).",
                "testng-config-failure-policy", citedIds);
        findings.add(configFinding);
        remediations.add(new Remediation(
                "r-testng-config-failure-policy",
                "Set TestNG configfailurepolicy=continue",
                "Configure lowercase <property><name>configfailurepolicy</name><value>continue</value></property> "
                        + "in maven-surefire-plugin <properties> (or configFailurePolicy=\"continue\" on the TestNG "
                        + "<suite>) so transient @BeforeMethod failures do not skip remaining healthy tests (#8291).",
                List.of(configFinding.id()),
                citedIds));
    }

    private static boolean hasConfigFailurePolicyContinue(EvidenceBundle bundle) {
        return bundle.evidence().stream()
                .filter(item -> item.category() == EvidenceCategory.DEPENDENCY_BUILD
                        || item.category() == EvidenceCategory.CONFIGURATION
                        || item.category() == EvidenceCategory.ENVIRONMENT
                        || item.category() == EvidenceCategory.OTHER)
                .map(item -> item.content() == null ? "" : item.content().toLowerCase(Locale.ROOT).replaceAll("\\s+", ""))
                .anyMatch(compact -> compact.contains("configfailurepolicy=continue")
                        || compact.contains("configfailurepolicy=\"continue\"")
                        || compact.contains("<name>configfailurepolicy</name><value>continue</value>"));
    }

    private static boolean isBeforeMethodCascade(List<EvidenceItem> failures, List<EvidenceItem> skipped) {
        if (hasBeforeMethodSignal(failures) || hasBeforeMethodSignal(skipped)) {
            return true;
        }
        if (failures.isEmpty()) {
            return false;
        }
        Set<String> failureSignatures = failures.stream()
                .map(item -> item.attributes().getOrDefault("signature", ""))
                .filter(sig -> !sig.isBlank())
                .collect(java.util.stream.Collectors.toSet());
        return skipped.stream()
                .map(item -> item.attributes().getOrDefault("signature", ""))
                .filter(failureSignatures::contains)
                .count() >= 2;
    }

    private static boolean hasBeforeMethodSignal(List<EvidenceItem> items) {
        return items.stream().anyMatch(item -> "setup".equals(item.attributes().get("fixturePhase"))
                || containsAny(searchText(item), "beforemethod", "@beforemethod", "configfailurepolicy"));
    }

    private static List<String> collectConfigFailureIds(List<EvidenceItem> failures, List<EvidenceItem> skipped) {
        Set<String> ids = new LinkedHashSet<>();
        failures.forEach(item -> ids.add(item.id()));
        skipped.forEach(item -> ids.add(item.id()));
        return ids.stream().sorted().toList();
    }

    private static void addHistoricalSignatureFinding(
            List<EvidenceItem> failures,
            EvidenceBundle current,
            List<EvidenceBundle> history,
            List<Finding> findings) {
        Set<String> historical = new LinkedHashSet<>();
        for (EvidenceBundle older : history == null ? List.<EvidenceBundle>of() : history) {
            older.evidence().stream()
                    .filter(DeterministicRuleEngine::clusterableFailure)
                    .map(item -> clusteringKey(item, older.evidence()))
                    .filter(signature -> !signature.isBlank())
                    .forEach(historical::add);
        }
        List<EvidenceItem> siblings = current == null ? List.of() : current.evidence();
        List<EvidenceItem> repeated = failures.stream()
                .filter(item -> historical.contains(clusteringKey(item, siblings)))
                .toList();
        if (!repeated.isEmpty()) {
            // S3-07 / #5973: Doctor JSON is the API — surface the cluster key on the finding so
            // Reporting / FailedRunDoctorNotifier cards can render it without a parallel detector.
            Set<String> clusterKeys = new LinkedHashSet<>();
            for (EvidenceItem item : repeated) {
                String key = clusteringKey(item, siblings);
                if (!key.isBlank()) {
                    clusterKeys.add(key);
                }
            }
            String keyText = clusterKeys.isEmpty() ? "unknown" : String.join(", ", clusterKeys);
            findings.add(finding("historical-signature", Finding.Kind.OBSERVATION,
                    CauseCategory.UNKNOWN, Finding.Severity.WARNING,
                    "Failure signature recurred across evidence bundles",
                    "A normalized current failure signature was also present in supplied historical bundles. "
                            + "Cluster key: " + keyText + ".",
                    "historical-signature-correlation",
                    repeated.stream().map(EvidenceItem::id).toList()));
        }
    }

    /**
     * Adds additive observation findings summarizing accessibility-audit evidence. These findings
     * never participate in rule matching or primary/contributing cause selection.
     *
     * @param bundle evidence bundle being diagnosed
     * @param findings mutable findings list to append to
     */
    private static void addAccessibilityFindings(EvidenceBundle bundle, List<Finding> findings) {
        List<EvidenceItem> audits = bundle.evidence().stream()
                .filter(item -> item.category() == EvidenceCategory.ACCESSIBILITY_AUDIT)
                .toList();
        for (EvidenceItem audit : audits) {
            int violations = integer(audit.attributes().get("violationsCount"), 0);
            if (violations <= 0) {
                continue;
            }
            int critical = integer(audit.attributes().get("criticalCount"), 0);
            int serious = integer(audit.attributes().get("seriousCount"), 0);
            int moderate = integer(audit.attributes().get("moderateCount"), 0);
            int minor = integer(audit.attributes().get("minorCount"), 0);
            Finding.Severity severity;
            if (critical > 0 || serious > 0) {
                severity = Finding.Severity.ERROR;
            } else if (moderate > 0) {
                severity = Finding.Severity.WARNING;
            } else {
                severity = Finding.Severity.INFO;
            }
            String pageName = audit.attributes().getOrDefault("pageName", "unknown page");
            String topRuleIds = audit.attributes().getOrDefault("topRuleIds", "");
            String detail = "Found " + violations + " accessibility violation(s) on " + pageName
                    + " (critical=" + critical + ", serious=" + serious + ", moderate=" + moderate
                    + ", minor=" + minor + ")"
                    + (topRuleIds.isBlank() ? "" : "; top rule id(s): " + topRuleIds) + ".";
            findings.add(finding("accessibility-" + audit.id(), Finding.Kind.OBSERVATION,
                    CauseCategory.PRODUCT, severity,
                    "Accessibility audit found violations",
                    detail,
                    "accessibility-audit", List.of(audit.id())));
        }
    }

    private static Diagnosis diagnosis(
            CauseCategory primary,
            List<CauseCategory> contributors,
            Confidence confidence,
            String summary,
            String rationale,
            List<Finding> findings,
            List<Remediation> remediations,
            List<String> missingEvidence) {
        return diagnosis(primary, contributors, confidence, summary, rationale,
                findings, remediations, missingEvidence, List.of());
    }

    private static Diagnosis diagnosis(
            CauseCategory primary,
            List<CauseCategory> contributors,
            Confidence confidence,
            String summary,
            String rationale,
            List<Finding> findings,
            List<Remediation> remediations,
            List<String> missingEvidence,
            List<RankedCause> rankedCauses) {
        return new Diagnosis(
                Diagnosis.CURRENT_SCHEMA_VERSION,
                primary,
                contributors,
                confidence,
                summary,
                rationale,
                findings.stream().sorted(Comparator.comparing(Finding::id)).toList(),
                remediations.stream().distinct().sorted(Comparator.comparing(Remediation::id)).toList(),
                missingEvidence.stream().distinct().sorted().toList(),
                rankedCauses);
    }

    /**
     * Builds all candidate ranked causes from rule matches, deduped to the highest-scoring
     * match per {@link CauseCategory} and ordered by descending trust percentage (ties broken
     * by earlier rule precedence). Runs even when deterministic precedence declines to select a
     * single primary cause, so contradictory-evidence bailouts still surface every competing
     * candidate with its own trust score and fix prompt.
     *
     * @param matches every rule that matched, in stable rule precedence order
     * @return ranked causes, most-trusted first
     */
    private static List<RankedCause> buildRankedCauses(List<RuleMatch> matches) {
        if (matches.isEmpty()) {
            return List.of();
        }
        List<Set<String>> evidenceIdSets = matches.stream()
                .<Set<String>>map(match -> match.evidence().stream()
                        .map(EvidenceItem::id)
                        .collect(java.util.stream.Collectors.toCollection(LinkedHashSet::new)))
                .toList();

        Map<CauseCategory, ScoredMatch> bestPerCategory = new LinkedHashMap<>();
        for (int position = 0; position < matches.size(); position++) {
            RuleMatch match = matches.get(position);
            Set<String> evidenceIds = evidenceIdSets.get(position);
            int contradictions = 0;
            if (match.rule().confidence() == Confidence.HIGH) {
                for (int other = 0; other < matches.size(); other++) {
                    Rule otherRule = matches.get(other).rule();
                    if (other == position || otherRule.confidence() != Confidence.HIGH
                            || otherRule.category() == match.rule().category()) {
                        continue;
                    }
                    if (java.util.Collections.disjoint(evidenceIds, evidenceIdSets.get(other))) {
                        contradictions++;
                    }
                }
            }
            DeterministicTrustScorer.TrustResult scored = DeterministicTrustScorer.score(
                    match.rule().confidence(), evidenceIds.size(), position, contradictions);
            ScoredMatch candidate = new ScoredMatch(match, position, scored, evidenceIds);
            ScoredMatch existing = bestPerCategory.get(match.rule().category());
            if (existing == null
                    || scored.trustPercentage() > existing.scored().trustPercentage()
                    || (scored.trustPercentage() == existing.scored().trustPercentage()
                            && position < existing.position())) {
                bestPerCategory.put(match.rule().category(), candidate);
            }
        }

        return bestPerCategory.values().stream()
                .sorted(Comparator
                        .comparingInt((ScoredMatch candidate) -> candidate.scored().trustPercentage())
                        .reversed()
                        .thenComparingInt(ScoredMatch::position))
                .map(candidate -> new RankedCause(
                        candidate.match().rule().category(),
                        candidate.scored().trustPercentage(),
                        candidate.match().rule().confidence(),
                        candidate.scored().rationale(),
                        candidate.evidenceIds().stream().sorted().toList(),
                        buildFixPrompt(candidate.match())))
                .toList();
    }

    /**
     * Builds a self-contained, deterministic fix prompt for one rule match, referencing the
     * rule title, cited failing test names with a bounded failure-message excerpt, and the
     * rule's recommended action text.
     *
     * @param match the rule match to describe
     * @return copy/paste-ready prompt text
     */
    private static String buildFixPrompt(RuleMatch match) {
        Rule rule = match.rule();
        StringBuilder prompt = new StringBuilder();
        prompt.append("SHAFT Doctor identified a potential root cause: ").append(rule.title()).append(".\n\n");
        prompt.append("Recommended action: ").append(rule.action()).append("\n\n");
        prompt.append("Failing evidence:\n");
        for (EvidenceItem item : match.evidence()) {
            String testName = item.attributes().getOrDefault("name", item.id());
            String message = item.attributes().getOrDefault("failureMessage", "");
            prompt.append("- ").append(testName).append(": ").append(truncateMessage(message)).append("\n");
        }
        prompt.append("\nApply only the smallest change directly supported by this cited evidence; ")
                .append("do not invent new locators, data, or assertions beyond what the evidence shows.");
        return prompt.toString();
    }

    private static String truncateMessage(String value) {
        String normalized = value == null ? "" : value.trim();
        if (normalized.isEmpty()) {
            return "No failure message was recorded.";
        }
        return normalized.length() <= 200 ? normalized : normalized.substring(0, 199).trim() + "…";
    }

    private record ScoredMatch(
            RuleMatch match,
            int position,
            DeterministicTrustScorer.TrustResult scored,
            Set<String> evidenceIds) {
    }

    private static Finding finding(
            String seed,
            Finding.Kind kind,
            CauseCategory category,
            Finding.Severity severity,
            String title,
            String detail,
            String ruleId,
            List<String> evidenceIds) {
        return new Finding("f-" + stableSuffix(seed), kind, category, severity,
                title, detail, ruleId, evidenceIds.stream().distinct().sorted().toList());
    }

    private static Remediation remediation(
            String seed,
            String title,
            String action,
            List<Finding> findings,
            List<String> evidenceIds) {
        return new Remediation("r-" + stableSuffix(seed), title, action,
                findings.stream().map(Finding::id).distinct().sorted().toList(),
                evidenceIds.stream().distinct().sorted().toList());
    }

    private static String stableSuffix(String value) {
        return DoctorHashing.sha256(value.getBytes(StandardCharsets.UTF_8)).substring(0, 16);
    }

    /**
     * Whether an evidence item participates in unique-error / historical-signature clustering
     * (failed/broken Allure results or items that already carry a {@code clusterFingerprint}).
     *
     * @param item evidence item
     * @return true when the item can contribute a clustering key
     */
    public static boolean clusterableFailure(EvidenceItem item) {
        String status = item.attributes().get("status");
        return (status != null && FAILURE_STATUSES.contains(status))
                || !item.attributes().getOrDefault("clusterFingerprint", "").isBlank();
    }

    /**
     * Doctor historical-signature clustering key for one item (issue #5969 / S3-03).
     *
     * @param item evidence item
     * @return fingerprint when present, else normalized {@code signature}
     */
    public static String clusteringKey(EvidenceItem item) {
        return clusteringKey(item, List.of());
    }

    /**
     * Doctor historical-signature clustering key, preferring {@code clusterFingerprint} on the item
     * or a diagnostics sibling in the same bundle (same rule as historical-signature-correlation).
     *
     * @param item evidence item
     * @param siblings other items in the same bundle (may include diagnostics fingerprints)
     * @return non-blank signature key, or blank when none can be derived
     */
    public static String clusteringKey(EvidenceItem item, List<EvidenceItem> siblings) {
        String fingerprint = item.attributes().getOrDefault("clusterFingerprint", "");
        if (!fingerprint.isBlank()) {
            return fingerprint;
        }
        for (EvidenceItem sibling : siblings) {
            String shared = sibling.attributes().getOrDefault("clusterFingerprint", "");
            if (!shared.isBlank()) {
                return shared;
            }
        }
        return item.attributes().getOrDefault("signature", "");
    }

    private static long start(EvidenceItem item) {
        try {
            return Long.parseLong(item.attributes().getOrDefault("start", "0"));
        } catch (NumberFormatException exception) {
            return 0;
        }
    }

    private static String searchText(EvidenceItem item) {
        return (item.attributes().getOrDefault("failureMessage", "") + "\n"
                + item.attributes().getOrDefault("traceTop", "") + "\n"
                + item.attributes().getOrDefault("fixturePhase", "") + "\n"
                + (item.content() == null ? "" : item.content()))
                .toLowerCase(Locale.ROOT);
    }

    private static boolean containsAny(String text, String... needles) {
        for (String needle : needles) {
            if (text.contains(needle)) {
                return true;
            }
        }
        return false;
    }

    private static boolean matchesAreDisjoint(List<RuleMatch> matches) {
        List<Set<String>> evidenceSets = matches.stream()
                .filter(match -> match.rule().confidence() == Confidence.HIGH)
                .map(match -> match.evidence().stream().map(EvidenceItem::id)
                        .collect(java.util.stream.Collectors.toSet()))
                .toList();
        for (int left = 0; left < evidenceSets.size(); left++) {
            for (int right = left + 1; right < evidenceSets.size(); right++) {
                if (!java.util.Collections.disjoint(evidenceSets.get(left), evidenceSets.get(right))) {
                    return false;
                }
            }
        }
        return true;
    }

    private static int integer(String value, int fallback) {
        try {
            return Integer.parseInt(value);
        } catch (NumberFormatException exception) {
            return fallback;
        }
    }

    private void addProjectLoadErrorFindings(List<Finding> findings) {
        int index = 0;
        for (String error : projectLoadErrors) {
            findings.add(finding("project-rule-error-" + index, Finding.Kind.OBSERVATION,
                    CauseCategory.ENVIRONMENT_CONFIGURATION, Finding.Severity.WARNING,
                    "Project pattern rule failed closed",
                    error,
                    "project-pattern-fail-closed", List.of()));
            index++;
        }
    }

    private static Rule toRule(ProjectPatternRuleLoader.CompiledProjectRule project) {
        return new Rule(
                project.id(),
                project.category(),
                project.confidence(),
                project::matches,
                project.title(),
                project.action());
    }

    private static final java.util.regex.Pattern NOT_RUNNING_JSON_PATTERN =
            java.util.regex.Pattern.compile("\"applicationstate\"\\s*:\\s*\"not_running\"");

    private static boolean matchesMobileAutCrash(String text) {
        if (containsAny(text,
                "aut crashed or exited foreground",
                "fatal exception",
                "applicationstate=not_running",
                "android:id/aerr_close",
                "app keeps stopping")) {
            return true;
        }
        if (NOT_RUNNING_JSON_PATTERN.matcher(text).find()) {
            return true;
        }
        return text.contains("androidruntime")
                && containsAny(text, "exception", "fatal", "crash", "process:", "androidruntimefatallogs");
    }

    private static List<EvidenceItem> linkFailuresToSupplementalAutCrash(
            Rule rule, List<EvidenceItem> matched, List<EvidenceItem> failures) {
        if (!"mobile-aut-crash".equals(rule.id())
                || failures.isEmpty()
                || matched.stream().anyMatch(item -> item.category() == EvidenceCategory.ALLURE_RESULT)) {
            return matched;
        }
        List<EvidenceItem> combined = new ArrayList<>(matched);
        for (EvidenceItem failure : failures) {
            if (failures.size() == 1 || containsAny(searchText(failure),
                    "nosuchelementexception", "no such element", "unable to locate element", "timed out")) {
                combined.add(failure);
            }
        }
        return List.copyOf(combined);
    }

    private static Rule rule(
            String id,
            CauseCategory category,
            Confidence confidence,
            Predicate<String> textPredicate,
            String title,
            String action) {
        return new Rule(id, category, confidence,
                item -> textPredicate.test(searchText(item)), title, action);
    }

    private static <T> List<T> append(List<T> values, T value) {
        List<T> copy = new ArrayList<>(values);
        copy.add(value);
        return List.copyOf(copy);
    }

    private record Rule(
            String id,
            CauseCategory category,
            Confidence confidence,
            Predicate<EvidenceItem> matcher,
            String title,
            String action) {
    }

    private record RuleMatch(Rule rule, List<EvidenceItem> evidence) {
    }

    private record RetrySummary(boolean hiddenFailure) {
    }
}
