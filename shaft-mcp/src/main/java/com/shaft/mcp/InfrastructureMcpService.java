package com.shaft.mcp;

import com.shaft.infrastructure.InfrastructureSetupService;
import com.shaft.infrastructure.AndroidSetupRequest;
import com.shaft.infrastructure.ManagedEnvironment;
import com.shaft.infrastructure.SetupApproval;
import com.shaft.infrastructure.SetupCatalog;
import com.shaft.infrastructure.SetupOperation;
import com.shaft.infrastructure.SetupPlan;
import com.shaft.infrastructure.SetupPlanJson;
import com.shaft.infrastructure.SetupProfile;
import com.shaft.infrastructure.SetupReceipt;
import com.shaft.infrastructure.SetupReport;
import com.shaft.infrastructure.SetupSelection;
import com.shaft.infrastructure.SetupTarget;
import org.jspecify.annotations.Nullable;
import org.springframework.ai.tool.annotation.Tool;
import org.springframework.ai.tool.annotation.ToolParam;
import org.springframework.stereotype.Service;
import tools.jackson.core.type.TypeReference;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.ObjectMapper;

import java.io.IOException;
import java.net.URI;
import java.net.http.HttpClient;
import java.net.http.HttpRequest;
import java.net.http.HttpResponse;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.security.MessageDigest;
import java.time.Duration;
import java.time.Instant;
import java.util.Base64;
import java.util.HexFormat;
import java.util.LinkedHashMap;
import java.util.LinkedHashSet;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;

/** MCP adapter over the provider-neutral setup coordinator. */
@Service
public final class InfrastructureMcpService {
    private static final ObjectMapper MAPPER = new ObjectMapper();
    private final InfrastructureSetupService coordinator;
    private final McpWorkspacePolicy workspacePolicy;
    private final CloudHttpExecutor cloudExecutor;

    @FunctionalInterface
    interface CloudHttpExecutor {
        HttpResponseSnapshot execute(String method, String uri, String basicAuthUser, String basicAuthKey, @Nullable Path uploadFile)
                throws IOException, InterruptedException;
    }

    record HttpResponseSnapshot(int statusCode, String body) {
    }

    /**
     * Creates the setup tool service with the built-in providers.
     */
    public InfrastructureMcpService() {
        this(InfrastructureSetupService.builtIn());
    }

    InfrastructureMcpService(InfrastructureSetupService coordinator) {
        this(coordinator, McpWorkspacePolicy.current(), defaultCloudExecutor());
    }

    InfrastructureMcpService(
            InfrastructureSetupService coordinator,
            McpWorkspacePolicy workspacePolicy,
            CloudHttpExecutor cloudExecutor) {
        this.coordinator = Objects.requireNonNull(coordinator, "coordinator");
        this.workspacePolicy = Objects.requireNonNull(workspacePolicy, "workspacePolicy");
        this.cloudExecutor = Objects.requireNonNull(cloudExecutor, "cloudExecutor");
    }

    /**
     * Queries active/queued parallel session capacity for BrowserStack or LambdaTest using env credentials only (#8339).
     *
     * @param provider cloud provider ({@code browserstack} or {@code lambdatest})
     * @return session status map without secrets
     */
    @Tool(name = "cloud_session_status", description = "queries active and queued cloud test sessions for BrowserStack or LambdaTest using environment credentials without logging secrets")
    public Map<String, Object> cloudSessionStatus(
            @ToolParam(description = "cloud provider: browserstack or lambdatest") String provider) {
        String prov = normalizeCloudProvider(provider);
        String user = System.getenv("browserstack".equals(prov) ? "BROWSERSTACK_USERNAME" : "LT_USERNAME");
        String key = System.getenv("browserstack".equals(prov) ? "BROWSERSTACK_ACCESS_KEY" : "LT_ACCESS_KEY");
        if (user == null || user.isBlank() || key == null || key.isBlank()) {
            Map<String, Object> missing = new LinkedHashMap<>();
            missing.put("provider", prov);
            missing.put("configured", false);
            missing.put("status", "CREDENTIALS_MISSING");
            missing.put("message", "Set env vars for `" + prov + "` (`"
                    + ("browserstack".equals(prov) ? "BROWSERSTACK_USERNAME/BROWSERSTACK_ACCESS_KEY" : "LT_USERNAME/LT_ACCESS_KEY") + "`).");
            return missing;
        }
        String url = "browserstack".equals(prov)
                ? "https://api.browserstack.com/automate/plan.json"
                : "https://api.lambdatest.com/automation/api/v1/org/concurrency";
        try {
            HttpResponseSnapshot res = cloudExecutor.execute("GET", url, user, key, null);
            Map<String, Object> out = new LinkedHashMap<>();
            out.put("provider", prov);
            out.put("configured", true);
            out.put("httpStatus", res.statusCode());
            out.put("payload", safeJsonOrText(res.body()));
            return out;
        } catch (IOException | InterruptedException exception) {
            if (exception instanceof InterruptedException) {
                Thread.currentThread().interrupt();
            }
            throw new IllegalStateException("Failed to query cloud session status for " + prov, exception);
        }
    }

    /**
     * Computes app SHA-256, uploads or stages a mobile app to BrowserStack/LambdaTest, and records alias metadata in {@code .shaft/cloud-apps.json} (#8339).
     *
     * @param provider cloud provider ({@code browserstack} or {@code lambdatest})
     * @param appPath workspace-relative binary path
     * @param customId optional friendly alias id
     * @return recorded upload metadata
     */
    @Tool(name = "cloud_app_upload", description = "uploads a mobile .apk/.ipa app to BrowserStack or LambdaTest via env credentials and records its app URL + SHA-256 in .shaft/cloud-apps.json")
    public Map<String, Object> cloudAppUpload(
            @ToolParam(description = "cloud provider: browserstack or lambdatest") String provider,
            @ToolParam(description = "workspace-relative .apk/.ipa/.zip path") String appPath,
            @ToolParam(required = false, description = "optional friendly alias id") @Nullable String customId) {
        String prov = normalizeCloudProvider(provider);
        Path resolvedApp = workspacePolicy.existing(appPath, "Cloud app binary path");
        String sha256 = sha256Hex(resolvedApp);
        Path fileName = resolvedApp.getFileName();
        String defaultAlias = fileName == null ? resolvedApp.toString() : fileName.toString();
        String alias = (customId == null || customId.isBlank()) ? defaultAlias : customId.trim();
        String user = requireCloudEnv("browserstack".equals(prov) ? "BROWSERSTACK_USERNAME" : "LT_USERNAME", prov);
        String key = requireCloudEnv("browserstack".equals(prov) ? "BROWSERSTACK_ACCESS_KEY" : "LT_ACCESS_KEY", prov);
        String url = "browserstack".equals(prov)
                ? "https://api-cloud.browserstack.com/app-automate/upload"
                : "https://manual-api.lambdatest.com/app/upload/realDevice";
        String appUrl = executeCloudUpload(prov, url, user, key, resolvedApp);
        return recordUploadedApp(prov, alias, appUrl, sha256);
    }

    private static String requireCloudEnv(String varName, String prov) {
        String value = System.getenv(varName);
        if (value == null || value.isBlank()) {
            throw new IllegalStateException("Missing cloud credentials in environment for `" + prov + "`.");
        }
        return value;
    }

    private String executeCloudUpload(String prov, String url, String user, String key, Path resolvedApp) {
        try {
            HttpResponseSnapshot res = cloudExecutor.execute("POST", url, user, key, resolvedApp);
            JsonNode bodyNode = MAPPER.readTree(res.body());
            String appUrl = bodyNode.path("app_url").asText(bodyNode.path("data").path("app_url").asText(""));
            if (res.statusCode() >= 400 || appUrl.isBlank()) {
                throw new IllegalStateException("Cloud upload failed (" + res.statusCode() + "): " + res.body());
            }
            return appUrl;
        } catch (IOException | InterruptedException exception) {
            if (exception instanceof InterruptedException) {
                Thread.currentThread().interrupt();
            }
            throw new IllegalStateException("Cloud app upload failed for " + prov, exception);
        }
    }

    private Map<String, Object> recordUploadedApp(String prov, String alias, String appUrl, String sha256) {
        try {
            Map<String, Object> entry = new LinkedHashMap<>();
            entry.put("provider", prov);
            entry.put("customId", alias);
            entry.put("appUrl", appUrl);
            entry.put("sha256", sha256);
            entry.put("uploadedAt", Instant.now().toString());
            persistCloudAppRegistry(workspacePolicy.root(), alias, entry);
            return entry;
        } catch (IOException exception) {
            throw new IllegalStateException("Failed to persist cloud app registry for " + prov, exception);
        }
    }

    private static String normalizeCloudProvider(@Nullable String provider) {
        if (provider == null || provider.isBlank()) {
            return "browserstack";
        }
        String lower = provider.trim().toLowerCase(Locale.ROOT);
        if (!"browserstack".equals(lower) && !"lambdatest".equals(lower)) {
            throw new IllegalArgumentException("Unsupported cloud provider: " + provider);
        }
        return lower;
    }

    private static void persistCloudAppRegistry(Path root, String alias, Map<String, Object> entry) throws IOException {
        Path registry = root.resolve(".shaft/cloud-apps.json").normalize();
        Path parent = registry.getParent();
        if (parent != null) {
            Files.createDirectories(parent);
        }
        Map<String, Object> current = new LinkedHashMap<>();
        if (Files.isRegularFile(registry)) {
            current.putAll(MAPPER.readValue(
                    Files.readString(registry, StandardCharsets.UTF_8),
                    new TypeReference<Map<String, Object>>() {}));
        }
        current.put(alias, entry);
        Files.writeString(registry, MAPPER.writerWithDefaultPrettyPrinter().writeValueAsString(current), StandardCharsets.UTF_8);
    }

    private static Object safeJsonOrText(@Nullable String body) {
        try {
            return MAPPER.readValue(body == null ? "" : body, Object.class);
        } catch (Exception ignored) {
            // Fall back to bounded plain string when upstream response is non-JSON.
            return body == null ? "" : body;
        }
    }

    private static String sha256Hex(Path file) {
        try {
            MessageDigest md = MessageDigest.getInstance("SHA-256");
            return HexFormat.of().formatHex(md.digest(Files.readAllBytes(file)));
        } catch (Exception exception) {
            throw new IllegalStateException("Failed to hash cloud app artifact", exception);
        }
    }

    private static CloudHttpExecutor defaultCloudExecutor() {
        HttpClient client = HttpClient.newBuilder().connectTimeout(Duration.ofSeconds(15)).build();
        return (method, uri, user, key, file) -> {
            String auth = Base64.getEncoder().encodeToString((user + ":" + key).getBytes(StandardCharsets.UTF_8));
            HttpRequest.Builder req = HttpRequest.newBuilder(URI.create(uri))
                    .timeout(Duration.ofSeconds(60))
                    .header("Authorization", "Basic " + auth);
            if ("POST".equals(method) && file != null) {
                req.header("Content-Type", "application/octet-stream")
                        .POST(HttpRequest.BodyPublishers.ofFile(file));
            } else {
                req.GET();
            }
            HttpResponse<String> resp = client.send(req.build(), HttpResponse.BodyHandlers.ofString(StandardCharsets.UTF_8));
            String body = resp.body();
            return new HttpResponseSnapshot(resp.statusCode(), body == null ? "" : body);
        };
    }

    /** Returns the catalog of setup providers. */
    @Tool(name = "setup_catalog", description = "returns the deterministic SHAFT setup profiles, targets, and capabilities")
    public SetupCatalog setupCatalog() {
        return coordinator.catalog();
    }

    /** Checks the requested setup and reports problems without changing anything. */
    @Tool(name = "setup_doctor", description = "diagnoses a setup profile without installing, downloading, or starting services")
    public SetupReport setupDoctor(@ToolParam(description = "setup profile, paths, policy, and components")
                                   McpSetupRequest request) {
        McpSetupRequest value = requireRequest(request);
        return coordinator.status(value.options(), value.selection());
    }

    /** Reports the current state of the requested setup. */
    @Tool(name = "setup_status", description = "returns actual read-only readiness for a registered setup profile")
    public SetupReport setupStatus(@ToolParam(description = "setup profile, paths, policy, and components")
                                   McpSetupRequest request) {
        McpSetupRequest value = requireRequest(request);
        return coordinator.status(value.options(), value.selection());
    }

    /** Verifies that the requested setup is installed and healthy. */
    @Tool(name = "setup_verify", description = "verifies exact setup readiness without mutating the host")
    public SetupReport setupVerify(@ToolParam(description = "setup profile, paths, policy, and components")
                                   McpSetupRequest request) {
        McpSetupRequest value = requireRequest(request);
        return coordinator.verify(value.options(), value.selection());
    }

    /** Plans the requested setup and returns the plan with the digest to approve. */
    @Tool(name = "setup_plan", description = "creates an exact reviewable setup plan and approval digest without mutating the host")
    public McpSetupPlanResult setupPlan(
            @ToolParam(description = "setup profile, ownership mode, paths, policy, and components")
            McpSetupRequest request) {
        McpSetupRequest value = requireRequest(request);
        SetupOperation operation = value.setupOperation();
        SetupPlan plan = operation == SetupOperation.INSTALL
                ? coordinator.plan(value.options(), value.selection())
                : coordinator.plan(value.options(), value.selection(), operation);
        return new McpSetupPlanResult(plan, SetupPlanJson.write(plan), plan.digest());
    }

    /**
     * Installs an approved plan after checking its digest and accepted licenses.
     *
     * @throws IOException when an artifact cannot be fetched or written
     */
    @Tool(name = "setup_install", description = "installs one reviewed setup plan after exact digest and license approval")
    public SetupReceipt setupInstall(
            @ToolParam(description = "exact plan JSON returned by setup_plan") String planJson,
            @ToolParam(description = "exact plan digest explicitly approved by the caller") String approvedDigest,
            @ToolParam(required = false, description = "explicitly accepted license identifiers")
            @Nullable List<String> acceptedLicenses,
            @ToolParam(description = "the same paths and execution policy used to create the plan")
            McpSetupRequest request) throws IOException {
        if (planJson == null || planJson.isBlank()) throw new IllegalArgumentException("planJson must not be blank.");
        SetupPlan plan = parsePlan(planJson);
        McpSetupRequest value = requireRequest(request);
        if (SetupOperation.fromPlan(plan) != value.setupOperation()) {
            throw new IllegalArgumentException("Setup plan operation does not match the request.");
        }
        SetupSelection selection = installSelection(plan, value);
        return coordinator.install(plan, new SetupApproval(approvedDigest, Instant.now(),
                new LinkedHashSet<>(acceptedLicenses == null ? List.of() : acceptedLicenses)),
                value.options(), selection);
    }

    /**
     * Starts the services of a setup profile (legacy capability query form).
     *
     * @throws IOException when the services cannot be started
     */
    @Tool(name = "setup_start", description = "starts one managed service from an exact reviewed setup plan; profile-only calls remain supported as legacy capability queries")
    public McpSetupLifecycleResult setupStart(
            @ToolParam(required = false, description = "legacy setup profile capability query") @Nullable String profile,
            @ToolParam(required = false, description = "exact plan JSON returned by setup_plan") @Nullable String planJson,
            @ToolParam(required = false, description = "exact plan digest explicitly approved by the caller")
            @Nullable String approvedDigest,
            @ToolParam(required = false, description = "explicitly accepted license identifiers")
            @Nullable List<String> acceptedLicenses,
            @ToolParam(required = false, description = "the same paths and execution policy used to create the plan")
            @Nullable McpSetupRequest request) throws IOException {
        if (planJson == null || planJson.isBlank()) return setupStart(profile);
        requireMatchingOptionalProfile(profile, request);
        return setupStart(planJson, approvedDigest, acceptedLicenses, request);
    }

    /**
     * Installs an approved plan if needed and starts its services.
     *
     * @throws IOException when the services cannot be started
     */
    public McpSetupLifecycleResult setupStart(
            String planJson, @Nullable String approvedDigest, @Nullable List<String> acceptedLicenses, @Nullable McpSetupRequest request)
            throws IOException {
        SetupPlan plan = reviewedLifecyclePlan(planJson, request);
        McpSetupRequest value = requireRequest(request);
        try {
            ManagedEnvironment environment = coordinator.start(plan, approval(approvedDigest, acceptedLicenses),
                    value.options(), lifecycleSelection(plan, value));
            // The MCP operation establishes a persistent provider lease; setup_stop owns its explicit release.
            return new McpSetupLifecycleResult(true, plan.profile().name(), "start",
                    "Started the SHAFT-owned managed service.",
                    environment.endpoint().map(Object::toString).orElse(""),
                    environment.connectionProperties(), environment.receipt().planDigest(), "");
        } catch (UnsupportedOperationException unsupported) {
            return unsupported(plan.profile().name(), "start");
        }
    }

    /**
     * Stops the services of a setup profile (legacy capability query form).
     *
     * @throws IOException when the services cannot be stopped
     */
    @Tool(name = "setup_stop", description = "stops one SHAFT-owned service using an exact reviewed setup plan; profile-only calls remain supported as legacy capability queries")
    public McpSetupLifecycleResult setupStop(
            @ToolParam(required = false, description = "legacy setup profile capability query") @Nullable String profile,
            @ToolParam(required = false, description = "exact plan JSON returned by setup_plan") @Nullable String planJson,
            @ToolParam(required = false, description = "exact plan digest explicitly approved by the caller")
            @Nullable String approvedDigest,
            @ToolParam(required = false, description = "explicitly accepted license identifiers")
            @Nullable List<String> acceptedLicenses,
            @ToolParam(required = false, description = "the same paths and execution policy used to create the plan")
            @Nullable McpSetupRequest request) throws IOException {
        if (planJson == null || planJson.isBlank()) return setupStop(profile);
        requireMatchingOptionalProfile(profile, request);
        return setupStop(planJson, approvedDigest, acceptedLicenses, request);
    }

    /**
     * Stops the services started for an approved plan.
     *
     * @throws IOException when the services cannot be stopped
     */
    public McpSetupLifecycleResult setupStop(
            String planJson, @Nullable String approvedDigest, @Nullable List<String> acceptedLicenses, @Nullable McpSetupRequest request)
            throws IOException {
        SetupPlan plan = reviewedLifecyclePlan(planJson, request);
        McpSetupRequest value = requireRequest(request);
        try {
            boolean stopped = coordinator.stop(plan, approval(approvedDigest, acceptedLicenses),
                    value.options(), lifecycleSelection(plan, value));
            return new McpSetupLifecycleResult(true, plan.profile().name(), "stop",
                    stopped ? "Stopped the SHAFT-owned managed service."
                            : "No live SHAFT-owned managed service exists.",
                    "", Map.of(), plan.digest(), "");
        } catch (UnsupportedOperationException unsupported) {
            return unsupported(plan.profile().name(), "stop");
        }
    }

    /**
     * Returns the service logs of a setup profile (legacy capability query form).
     *
     * @throws IOException when the logs cannot be read
     */
    @Tool(name = "setup_logs", description = "reads bounded logs for a SHAFT-owned setup service without mutating the host; profile-only calls remain supported as legacy capability queries")
    public McpSetupLifecycleResult setupLogs(
            @ToolParam(required = false, description = "legacy setup profile capability query") @Nullable String profile,
            @ToolParam(required = false, description = "setup profile, owned paths, policy, and components")
            @Nullable McpSetupRequest request) throws IOException {
        if (request == null) return setupLogs(profile);
        requireMatchingOptionalProfile(profile, request);
        return setupLogs(request);
    }

    /**
     * Returns the service logs of the requested setup.
     *
     * @throws IOException when the logs cannot be read
     */
    public McpSetupLifecycleResult setupLogs(
            McpSetupRequest request) throws IOException {
        McpSetupRequest value = requireRequest(request);
        try {
            String logs = coordinator.logs(value.options(), value.selection());
            return new McpSetupLifecycleResult(true, value.setupProfile().name(), "logs",
                    logs.isEmpty() ? "No owned logs exist." : "Read bounded SHAFT-owned logs.",
                    "", Map.of(), "", logs);
        } catch (UnsupportedOperationException unsupported) {
            return unsupported(value.setupProfile().name(), "logs");
        }
    }

    /** @deprecated Profile-only lifecycle calls cannot carry an exact reviewed plan and approval. */
    @Deprecated(since = "10.3", forRemoval = false)
    public McpSetupLifecycleResult setupStart(@Nullable String profile) {
        return unsupported(profile, "start");
    }

    /** @deprecated Profile-only lifecycle calls cannot carry an exact reviewed plan and approval. */
    @Deprecated(since = "10.3", forRemoval = false)
    public McpSetupLifecycleResult setupStop(@Nullable String profile) {
        return unsupported(profile, "stop");
    }

    /** @deprecated Profile-only lifecycle calls cannot identify provider-owned paths safely. */
    @Deprecated(since = "10.3", forRemoval = false)
    public McpSetupLifecycleResult setupLogs(@Nullable String profile) {
        return unsupported(profile, "logs");
    }

    private static McpSetupRequest requireRequest(@Nullable McpSetupRequest request) {
        if (request == null) {
            throw new NullPointerException("request");
        }
        return request;
    }

    private static void requireMatchingOptionalProfile(@Nullable String profile, @Nullable McpSetupRequest request) {
        if (profile == null || profile.isBlank()) return;
        if (parseProfile(profile) != requireRequest(request).setupProfile()) {
            throw new IllegalArgumentException("profile does not match the lifecycle request.");
        }
    }

    private static SetupPlan parsePlan(String planJson) {
        try {
            return SetupPlanJson.read(planJson);
        } catch (RuntimeException invalid) {
            throw new IllegalArgumentException("planJson is not a valid strict setup plan.", invalid);
        }
    }

    private static SetupPlan reviewedLifecyclePlan(@Nullable String planJson, @Nullable McpSetupRequest request) {
        if (planJson == null || planJson.isBlank()) throw new IllegalArgumentException("planJson must not be blank.");
        SetupPlan plan = parsePlan(planJson);
        McpSetupRequest value = requireRequest(request);
        if (value.setupOperation() != SetupOperation.INSTALL || SetupOperation.fromPlan(plan) != SetupOperation.INSTALL) {
            throw new IllegalArgumentException("Managed service lifecycle requires an INSTALL setup plan.");
        }
        if (plan.profile() != value.setupProfile()) {
            throw new IllegalArgumentException("Setup plan profile does not match the request.");
        }
        return plan;
    }

    private static SetupApproval approval(@Nullable String approvedDigest, @Nullable List<String> acceptedLicenses) {
        return new SetupApproval(Objects.requireNonNullElse(approvedDigest, ""), Instant.now(),
                new LinkedHashSet<>(acceptedLicenses == null ? List.of() : acceptedLicenses));
    }

    private static SetupSelection lifecycleSelection(SetupPlan plan, McpSetupRequest request) {
        if (plan.profile() == SetupProfile.MOBILE_ANDROID) {
            SetupSelection selected = AndroidSetupRequest.fromPlan(plan).toSelection();
            if (!request.components().isEmpty() && !selected.equals(request.selection())) {
                throw new IllegalArgumentException("components do not match the reviewed Android plan.");
            }
            return selected;
        }
        return request.selection();
    }

    private static SetupSelection installSelection(SetupPlan plan, McpSetupRequest request) {
        if (plan.profile() != SetupProfile.OCR) return request.selection();
        List<String> fromPlan = plan.actions().stream().map(action -> {
            int separator = action.version().lastIndexOf(':');
            if (action.target() != SetupTarget.OCR_TESSDATA || separator < 0) {
                throw new IllegalArgumentException("OCR plan contains an unsupported action.");
            }
            return action.version().substring(separator + 1);
        }).toList();
        SetupSelection selected = new SetupSelection(fromPlan);
        if (!request.components().isEmpty() && !selected.equals(request.selection())) {
            throw new IllegalArgumentException("components do not match the reviewed OCR plan.");
        }
        return selected;
    }

    private static McpSetupLifecycleResult unsupported(@Nullable String profile, String operation) {
        if (profile == null || profile.isBlank()) throw new IllegalArgumentException("profile must not be blank.");
        SetupProfile parsed = parseProfile(profile);
        return new McpSetupLifecycleResult(false, parsed.name(), operation,
                "Profile " + parsed + " does not currently own a " + operation + " lifecycle through MCP.");
    }

    private static SetupProfile parseProfile(String profile) {
        try {
            return SetupProfile.valueOf(profile.trim().toUpperCase(Locale.ROOT));
        } catch (IllegalArgumentException invalid) {
            throw new IllegalArgumentException("Unsupported setup profile: " + profile, invalid);
        }
    }
}
