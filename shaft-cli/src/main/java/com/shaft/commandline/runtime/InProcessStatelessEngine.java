package com.shaft.commandline.runtime;

import com.shaft.api.GraphQlRequestBuilder;
import com.shaft.api.RequestBuilder;
import com.shaft.api.SseEvent;
import com.shaft.capture.generate.ApiCodeGenerator;
import com.shaft.capture.guardrail.GeneratedCodeGuardrails;
import com.shaft.capture.guardrail.GithubWorkflowScaffolder;
import com.shaft.capture.guardrail.GuardrailCheckResult;
import com.shaft.commandline.mcp.McpException;
import com.shaft.commandline.util.Json;
import com.shaft.driver.SHAFT;
import com.shaft.gui.internal.image.VisualBaselinesManager;
import com.shaft.properties.internal.PropertyCatalogService;
import com.shaft.tools.io.PdfFileManager;
import io.restassured.http.ContentType;
import io.restassured.response.Response;
import org.jspecify.annotations.Nullable;
import tools.jackson.databind.JsonNode;
import tools.jackson.databind.node.ArrayNode;
import tools.jackson.databind.node.ObjectNode;

import java.io.IOException;
import java.io.InputStream;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.StandardOpenOption;
import java.security.MessageDigest;
import java.sql.Connection;
import java.sql.DriverManager;
import java.sql.PreparedStatement;
import java.sql.ResultSet;
import java.sql.ResultSetMetaData;
import java.util.ArrayList;
import java.util.HexFormat;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.CompletableFuture;
import java.util.regex.Pattern;

/**
 * In-process direct execution engine for stateless SHAFT CLI commands (api, db, file, terminal,
 * tools_search) that bypasses spawning a Spring Boot child JVM for sub-second CLI turnaround.
 */
public final class InProcessStatelessEngine {
    private static final Set<String> SUPPORTED_TOOLS = Set.of(
            "api_request",
            "api_generate_snippet",
            "api_graphql",
            "api_compare_json",
            "api_sse_sample",
            "db_query",
            "db_assert_query",
            "file_read",
            "file_write",
            "file_assert",
            "terminal_exec",
            "tools_search",
            "properties_list",
            "properties_validate",
            "properties_effective",
            "properties_profiles",
            "properties_init_secrets",
            "visual_baselines_list",
            "visual_baselines_resolve",
            "test_code_guardrails_check",
            "shaft_project_init_ci");

    private static final Pattern SECRET_PATTERN = Pattern.compile(
            "(?i)(password|passwd|token|secret|api[-_]?key|access[-_]?token|authorization)\\s*[=:]\\s*(?!Bearer\\s+\\*\\*\\*)\\S+");
    private static final Pattern BEARER_PATTERN = Pattern.compile("(?i)authorization\\s*:\\s*bearer\\s+\\S+");

    private InProcessStatelessEngine() {
    }

    /** Returns {@code true} if {@code toolName} is supported in-process without booting an MCP server. */
    public static boolean supports(String toolName) {
        return toolName != null && SUPPORTED_TOOLS.contains(toolName);
    }

    /** Executes the given stateless tool in-process using the supplied JSON arguments. */
    public static ExecutionResult execute(String toolName, ObjectNode args) {
        ObjectNode safeArgs = args == null ? Json.newObject() : args;
        return switch (toolName) {
            case "api_request" -> apiRequest(safeArgs);
            case "api_generate_snippet" -> apiGenerateSnippet(safeArgs);
            case "api_graphql" -> apiGraphql(safeArgs);
            case "api_compare_json" -> apiCompareJson(safeArgs);
            case "api_sse_sample" -> apiSseSample(safeArgs);
            case "db_query" -> dbQuery(safeArgs, false);
            case "db_assert_query" -> dbQuery(safeArgs, true);
            case "file_read" -> fileRead(safeArgs);
            case "file_write" -> fileWrite(safeArgs);
            case "file_assert" -> fileAssert(safeArgs);
            case "terminal_exec" -> terminalExec(safeArgs);
            case "tools_search" -> toolsSearch(safeArgs);
            case "properties_list" -> propertiesList(safeArgs);
            case "properties_validate" -> propertiesValidate(safeArgs);
            case "properties_effective" -> propertiesEffective(safeArgs);
            case "properties_profiles" -> propertiesProfiles(safeArgs);
            case "properties_init_secrets" -> propertiesInitSecrets(safeArgs);
            case "visual_baselines_list" -> visualBaselinesList(safeArgs);
            case "visual_baselines_resolve" -> visualBaselinesResolve(safeArgs);
            case "test_code_guardrails_check" -> testCodeGuardrailsCheck(safeArgs);
            case "shaft_project_init_ci" -> projectInitCi(safeArgs);
            default -> throw new McpException("Unsupported in-process stateless tool: " + toolName);
        };
    }

    private static ExecutionResult apiRequest(ObjectNode args) {
        String baseUrl = requireText(args, "baseUrl");
        String endpoint = optText(args, "endpoint", "");
        String method = optText(args, "method", "GET").toUpperCase(Locale.ROOT);
        SHAFT.API client = new SHAFT.API(baseUrl);
        RequestBuilder builder = startRequest(client, method, endpoint);
        Map<String, String> headers = applyHeaders(args, builder);
        String body = optText(args, "body", "");
        String contentType = optText(args, "contentType", body.isBlank() ? "" : ContentType.JSON.toString());
        if (!body.isBlank()) {
            builder.setContentType(contentType);
            builder.setRequestBody(body);
        }
        builder.performRequest();
        Response resp = client.getResponse();
        ObjectNode out = Json.newObject();
        out.put("statusCode", resp.getStatusCode());
        out.put("responseTimeMs", resp.getTime());
        out.put("body", resp.getBody() == null ? "" : resp.getBody().asString());
        maybePutJavaSnippet(args, out, baseUrl, endpoint, method, headers, body, contentType);
        return ExecutionResult.ok(out);
    }

    private static RequestBuilder startRequest(SHAFT.API client, String method, String endpoint) {
        return switch (method) {
            case "POST" -> client.post(endpoint);
            case "PUT" -> client.put(endpoint);
            case "PATCH" -> client.patch(endpoint);
            case "DELETE" -> client.delete(endpoint);
            default -> client.get(endpoint);
        };
    }

    private static Map<String, String> applyHeaders(ObjectNode args, RequestBuilder builder) {
        Map<String, String> headers = new LinkedHashMap<>();
        String headersJson = optText(args, "headersJson", "");
        if (!headersJson.isBlank()) {
            JsonNode h = Json.MAPPER.readTree(headersJson);
            h.properties().forEach(e -> {
                String value = e.getValue().asText();
                headers.put(e.getKey(), value);
                builder.addHeader(e.getKey(), value);
            });
        }
        return headers;
    }

    private static void maybePutJavaSnippet(
            ObjectNode args,
            ObjectNode out,
            String baseUrl,
            String endpoint,
            String method,
            Map<String, String> headers,
            String body,
            String contentType) {
        if (!args.path("emitJava").asBoolean(false)) {
            return;
        }
        Integer assertStatus = args.hasNonNull("assertStatus") ? args.get("assertStatus").asInt() : null;
        String assertJson = optText(args, "assertJson", "");
        out.put("javaSnippet", ApiCodeGenerator.generateSnippet(
                baseUrl, endpoint, method, headers, body, contentType,
                assertStatus, ApiCodeGenerator.parseAssertions(assertJson)));
    }

    private static ExecutionResult apiGenerateSnippet(ObjectNode args) {
        String baseUrl = optText(args, "baseUrl", "https://api.example.com");
        String endpoint = optText(args, "endpoint", "");
        String method = optText(args, "method", "GET");
        Map<String, String> headers = new LinkedHashMap<>();
        String headersJson = optText(args, "headersJson", "");
        if (!headersJson.isBlank()) {
            JsonNode h = Json.MAPPER.readTree(headersJson);
            h.properties().forEach(e -> headers.put(e.getKey(), e.getValue().asText()));
        }
        String body = optText(args, "body", "");
        String contentType = optText(args, "contentType", "");
        Integer assertStatus = args.hasNonNull("assertStatus") ? args.get("assertStatus").asInt() : null;
        String assertJson = optText(args, "assertJson", "");
        ObjectNode out = Json.newObject();
        out.put("javaSnippet", ApiCodeGenerator.generateSnippet(
                baseUrl, endpoint, method, headers, body, contentType,
                assertStatus, ApiCodeGenerator.parseAssertions(assertJson)));
        return ExecutionResult.ok(out);
    }

    private static ExecutionResult apiGraphql(ObjectNode args) {
        String baseUrl = requireText(args, "baseUrl");
        String endpoint = optText(args, "endpoint", "/graphql");
        String query = requireText(args, "query");
        SHAFT.API client = new SHAFT.API(baseUrl);
        GraphQlRequestBuilder gql = new GraphQlRequestBuilder(client, endpoint).query(query);
        String op = optText(args, "operationName", "");
        if (!op.isBlank()) {
            gql.operationName(op);
        }
        String vars = optText(args, "variablesJson", "");
        if (!vars.isBlank()) {
            gql.variables(Json.MAPPER.readValue(vars, Map.class));
        }
        gql.perform();
        Response resp = client.getResponse();
        ObjectNode out = Json.newObject();
        out.put("statusCode", resp.getStatusCode());
        out.put("body", resp.getBody() == null ? "" : resp.getBody().asString());
        return ExecutionResult.ok(out);
    }

    private static ExecutionResult apiCompareJson(ObjectNode args) {
        JsonNode expected = Json.MAPPER.readTree(requireText(args, "expectedJson"));
        JsonNode actual = Json.MAPPER.readTree(requireText(args, "actualJson"));
        boolean strict = "strict".equalsIgnoreCase(optText(args, "mode", "contains"));
        List<String> diffs = new ArrayList<>();
        diffNodes("$", expected, actual, strict, diffs);
        ObjectNode out = Json.newObject();
        out.put("matched", diffs.isEmpty());
        ArrayNode arr = out.putArray("differences");
        diffs.forEach(arr::add);
        return diffs.isEmpty() ? ExecutionResult.ok(out) : ExecutionResult.assertionFailure(out);
    }

    private static ExecutionResult apiSseSample(ObjectNode args) {
        String baseUrl = requireText(args, "baseUrl");
        String endpoint = optText(args, "endpoint", "");
        int cap = args.path("maxEvents").asInt(20);
        SHAFT.API client = new SHAFT.API(baseUrl);
        RequestBuilder req = "POST".equalsIgnoreCase(optText(args, "method", "GET"))
                ? client.post(endpoint)
                : client.get(endpoint);
        List<SseEvent> events = req.performStream(Math.max(1, Math.min(cap, 500)));
        ObjectNode out = Json.newObject();
        out.put("eventCount", events.size());
        ArrayNode arr = out.putArray("events");
        for (SseEvent evt : events) {
            ObjectNode n = arr.addObject();
            n.put("id", evt.id() == null ? "" : evt.id());
            n.put("event", evt.event() == null ? "message" : evt.event());
            n.put("data", evt.data() == null ? "" : evt.data());
        }
        return ExecutionResult.ok(out);
    }

    private static ExecutionResult dbQuery(ObjectNode args, boolean assertMode) {
        String sql = requireText(args, "sql").trim();
        ExecutionResult validation = validateReadOnlySql(sql);
        if (validation != null) {
            return validation;
        }
        String jdbcUrl = resolveJdbcUrl(args);
        String user = optText(args, "username", "");
        String pass = optText(args, "password", "");
        int limit = Math.max(1, Math.min(args.path("limit").asInt(100), 500));
        try (Connection conn = openJdbcConnection(jdbcUrl, user, pass)) {
            conn.setReadOnly(true);
            List<Map<String, Object>> rows = executeReadQuery(conn, sql, optText(args, "paramsJson", ""), limit);
            return buildDbResult(rows, args, assertMode);
        } catch (Exception ex) {
            return ExecutionResult.envError("Database query failed: " + ex.getMessage());
        }
    }

    private static @Nullable ExecutionResult validateReadOnlySql(String sql) {
        String stripped = stripSqlCommentsAndLiterals(sql);
        if (stripped.contains(";")) {
            return ExecutionResult.usageError("Stacked SQL statements are rejected in read-only db queries.");
        }
        String upper = stripped.trim().toUpperCase(Locale.ROOT);
        if (!upper.startsWith("SELECT") && !upper.startsWith("WITH")
                && !upper.startsWith("SHOW") && !upper.startsWith("PRAGMA")) {
            return ExecutionResult.usageError("Stateless db queries only allow read-only SELECT/WITH/SHOW/PRAGMA.");
        }
        if (upper.matches("(?s).*\\b(INSERT|UPDATE|DELETE|DROP|ALTER|TRUNCATE|CREATE|MERGE|REPLACE|CALL|EXEC|EXECUTE|GRANT|REVOKE|COPY|VACUUM)\\b.*")) {
            return ExecutionResult.usageError("Write or DDL keywords inside CTE/subquery are rejected in read-only db queries.");
        }
        return null;
    }

    private static Connection openJdbcConnection(String jdbcUrl, String user, String pass) throws Exception {
        return user.isBlank()
                ? DriverManager.getConnection(jdbcUrl)
                : DriverManager.getConnection(jdbcUrl, user, pass);
    }

    private static List<Map<String, Object>> executeReadQuery(
            Connection conn, String sql, String paramsJson, int limit) throws Exception {
        List<Map<String, Object>> rows = new ArrayList<>();
        try (PreparedStatement stmt = conn.prepareStatement(sql)) {
            if (!paramsJson.isBlank()) {
                @SuppressWarnings("unchecked")
                List<Object> params = Json.MAPPER.readValue(paramsJson, List.class);
                for (int i = 0; i < params.size(); i++) {
                    stmt.setObject(i + 1, params.get(i));
                }
            }
            stmt.setMaxRows(limit);
            try (ResultSet rs = stmt.executeQuery()) {
                collectRows(rs, rows);
            }
        }
        return rows;
    }

    private static void collectRows(ResultSet rs, List<Map<String, Object>> rows) throws Exception {
        ResultSetMetaData meta = rs.getMetaData();
        int cols = meta.getColumnCount();
        while (rs.next()) {
            Map<String, Object> row = new LinkedHashMap<>();
            for (int i = 1; i <= cols; i++) {
                row.put(meta.getColumnLabel(i), rs.getObject(i));
            }
            rows.add(row);
        }
    }

    private static ExecutionResult buildDbResult(List<Map<String, Object>> rows, ObjectNode args, boolean assertMode) {
        ObjectNode out = Json.newObject();
        out.put("rowCount", rows.size());
        out.set("rows", Json.MAPPER.valueToTree(rows));
        if (assertMode && args.hasNonNull("expectedRowCount")) {
            int expected = args.path("expectedRowCount").asInt();
            out.put("passed", rows.size() == expected);
            return rows.size() == expected ? ExecutionResult.ok(out) : ExecutionResult.assertionFailure(out);
        }
        return ExecutionResult.ok(out);
    }

    private static ExecutionResult fileRead(ObjectNode args) {
        Path path = resolveWorkspacePath(requireText(args, "path"));
        String mode = optText(args, "mode", "text").toLowerCase(Locale.ROOT);
        int cap = Math.max(1, Math.min(args.path("maxChars").asInt(16_000), 64_000));
        try {
            ObjectNode out = Json.newObject();
            out.put("path", path.toString());
            out.put("mode", mode);
            if ("checksum".equals(mode) || "sha256".equals(mode)) {
                out.put("sha256", sha256Hex(path));
            } else if ("pdf".equals(mode)) {
                String text = redact(PdfFileManager.readFileContent(path.toString()));
                out.put("content", text.length() <= cap ? text : text.substring(0, cap));
            } else {
                String text = redact(Files.readString(path, StandardCharsets.UTF_8));
                out.put("content", text.length() <= cap ? text : text.substring(0, cap));
            }
            return ExecutionResult.ok(out);
        } catch (IOException ex) {
            return ExecutionResult.usageError("Failed to read file: " + ex.getMessage());
        }
    }

    private static ExecutionResult fileWrite(ObjectNode args) {
        Path path = resolveWorkspacePath(requireText(args, "path"));
        String content = optText(args, "content", "");
        boolean append = args.path("append").asBoolean(false);
        try {
            Path parent = path.getParent();
            if (parent != null) {
                Files.createDirectories(parent);
            }
            if (append) {
                Files.writeString(path, content, StandardCharsets.UTF_8, StandardOpenOption.CREATE, StandardOpenOption.APPEND);
            } else {
                Files.writeString(path, content, StandardCharsets.UTF_8);
            }
            ObjectNode out = Json.newObject();
            out.put("path", path.toString());
            out.put("bytesWritten", content.getBytes(StandardCharsets.UTF_8).length);
            return ExecutionResult.ok(out);
        } catch (IOException ex) {
            return ExecutionResult.usageError("Failed to write file: " + ex.getMessage());
        }
    }

    private static ExecutionResult fileAssert(ObjectNode args) {
        Path path = resolveWorkspacePath(requireText(args, "path"));
        String cond = optText(args, "condition", "exists").toLowerCase(Locale.ROOT);
        String expected = optText(args, "expected", "");
        try {
            boolean passed = switch (cond) {
                case "not_exists" -> !Files.exists(path);
                case "exists" -> Files.exists(path);
                case "contains" -> Files.exists(path) && Files.readString(path, StandardCharsets.UTF_8).contains(expected);
                case "matches_regex" -> Files.exists(path)
                        && Pattern.compile(expected, Pattern.DOTALL).matcher(Files.readString(path, StandardCharsets.UTF_8)).find();
                case "checksum_equals" -> Files.exists(path) && expected.equalsIgnoreCase(sha256Hex(path));
                default -> throw new McpException("Unsupported file assert condition: " + cond);
            };
            ObjectNode out = Json.newObject();
            out.put("passed", passed);
            out.put("condition", cond);
            out.put("path", path.toString());
            return passed ? ExecutionResult.ok(out) : ExecutionResult.assertionFailure(out);
        } catch (IOException ex) {
            return ExecutionResult.usageError("Failed file assert: " + ex.getMessage());
        }
    }

    private static ExecutionResult terminalExec(ObjectNode args) {
        String cmd = requireText(args, "command");
        String wd = optText(args, "workingDir", ".");
        Path cwd = resolveWorkspacePath(wd);
        int timeoutSec = Math.max(1, Math.min(args.path("timeoutSeconds").asInt(30), 300));
        boolean win = System.getProperty("os.name", "").toLowerCase(Locale.ROOT).contains("win");
        List<String> argv = win ? List.of("cmd", "/c", cmd) : List.of("bash", "-lc", cmd);
        try {
            Process proc = new ProcessBuilder(argv).directory(cwd.toFile()).start();
            CompletableFuture<byte[]> stdoutFuture = CompletableFuture.supplyAsync(() -> readStreamQuietly(proc.getInputStream()));
            CompletableFuture<byte[]> stderrFuture = CompletableFuture.supplyAsync(() -> readStreamQuietly(proc.getErrorStream()));
            boolean done = proc.waitFor(timeoutSec, java.util.concurrent.TimeUnit.SECONDS);
            if (!done) {
                proc.destroyForcibly();
                return ExecutionResult.envError("Command timed out after " + timeoutSec + "s");
            }
            String stdout = redact(new String(stdoutFuture.get(5, java.util.concurrent.TimeUnit.SECONDS), StandardCharsets.UTF_8));
            String stderr = redact(new String(stderrFuture.get(5, java.util.concurrent.TimeUnit.SECONDS), StandardCharsets.UTF_8));
            ObjectNode out = Json.newObject();
            out.put("exitCode", proc.exitValue());
            out.put("stdout", stdout);
            out.put("stderr", stderr);
            return proc.exitValue() == 0 ? ExecutionResult.ok(out) : ExecutionResult.assertionFailure(out);
        } catch (Exception ex) {
            return ExecutionResult.envError("Terminal execution error: " + ex.getMessage());
        }
    }

    private static ExecutionResult toolsSearch(ObjectNode args) {
        String query = optText(args, "query", "").toLowerCase(Locale.ROOT);
        String surface = optText(args, "surface", "").toLowerCase(Locale.ROOT);
        int cap = Math.max(1, Math.min(args.path("limit").asInt(20), 100));
        try (InputStream stream = InProcessStatelessEngine.class.getResourceAsStream("/tool-index-cache.json")) {
            if (stream == null) {
                return ExecutionResult.envError("Bundled tool-index-cache.json missing.");
            }
            JsonNode root = Json.MAPPER.readTree(stream);
            ArrayNode matches = Json.MAPPER.createArrayNode();
            for (JsonNode entry : root.path("tools")) {
                String name = entry.path("name").asText();
                String desc = entry.path("description").asText();
                String service = entry.path("service").asText();
                if (!surface.isEmpty() && !name.toLowerCase(Locale.ROOT).startsWith(surface)
                        && !service.toLowerCase(Locale.ROOT).contains(surface)) {
                    continue;
                }
                if (!query.isEmpty() && !name.toLowerCase(Locale.ROOT).contains(query)
                        && !desc.toLowerCase(Locale.ROOT).contains(query)) {
                    continue;
                }
                ObjectNode match = matches.addObject();
                match.put("name", name);
                match.put("service", service);
                match.put("description", desc);
                if (matches.size() >= cap) {
                    break;
                }
            }
            ObjectNode out = Json.newObject();
            out.put("matchCount", matches.size());
            out.set("matches", matches);
            return ExecutionResult.ok(out);
        } catch (IOException ex) {
            return ExecutionResult.envError("Failed reading tool-index-cache.json: " + ex.getMessage());
        }
    }

    private static String resolveJdbcUrl(ObjectNode args) {
        String direct = optText(args, "jdbcUrl", "");
        if (!direct.isBlank()) {
            return direct;
        }
        String dialect = optText(args, "dialect", "H2").toUpperCase(Locale.ROOT);
        String host = optText(args, "host", "localhost");
        String port = optText(args, "port", "");
        String db = optText(args, "databaseName", "test");
        return switch (dialect) {
            case "POSTGRES_SQL", "POSTGRESQL", "POSTGRES" ->
                    "jdbc:postgresql://" + host + ":" + (port.isBlank() ? "5432" : port) + "/" + db;
            case "MY_SQL", "MYSQL" ->
                    "jdbc:mysql://" + host + ":" + (port.isBlank() ? "3306" : port) + "/" + db;
            case "SQLITE" -> db.startsWith("jdbc:") ? db : "jdbc:sqlite:" + db;
            default -> db.startsWith("jdbc:") ? db : "jdbc:h2:mem:" + db + ";DB_CLOSE_DELAY=-1";
        };
    }

    private static Path resolveWorkspacePath(String raw) {
        try {
            Path root = Path.of("").toAbsolutePath().toRealPath();
            Path resolved = root.resolve(raw).normalize();
            if (!resolved.startsWith(root)) {
                throw new McpException("Path escapes working directory: " + raw);
            }
            Path probe = resolved;
            while (probe != null && !Files.exists(probe)) {
                probe = probe.getParent();
            }
            if (probe == null || !probe.toRealPath().startsWith(root)) {
                throw new McpException("Symlink path escapes working directory: " + raw);
            }
            return resolved;
        } catch (IOException ex) {
            throw new McpException("Unable to verify workspace path: " + raw, ex);
        }
    }

    private static ExecutionResult propertiesList(ObjectNode args) {
        String category = optText(args, "category", "");
        String query = optText(args, "query", "");
        List<PropertyCatalogService.PropertyEntry> entries = PropertyCatalogService.list(category, query);
        ObjectNode out = Json.newObject();
        out.put("schemaVersion", "1.0");
        out.put("count", entries.size());
        out.set("properties", Json.MAPPER.valueToTree(entries));
        return ExecutionResult.ok(out);
    }

    private static ExecutionResult propertiesValidate(ObjectNode args) {
        Path root = Path.of(optText(args, "projectDir", "."));
        Map<String, Object> result = PropertyCatalogService.validate(
                root,
                optText(args, "profile", ""),
                optText(args, "platform", ""),
                optText(args, "execution", ""),
                optText(args, "deviceOs", ""),
                optText(args, "appAlias", ""));
        ObjectNode node = (ObjectNode) Json.MAPPER.valueToTree(result);
        return Boolean.TRUE.equals(result.get("passed"))
                ? ExecutionResult.ok(node)
                : ExecutionResult.assertionFailure(node);
    }

    private static ExecutionResult propertiesEffective(ObjectNode args) {
        Path root = Path.of(optText(args, "projectDir", "."));
        Map<String, String> overrides = new LinkedHashMap<>();
        String overridesJson = optText(args, "jvmOverridesJson", "");
        if (!overridesJson.isBlank()) {
            JsonNode tree = Json.MAPPER.readTree(overridesJson);
            tree.properties().forEach(e -> overrides.put(e.getKey(), e.getValue().asText()));
        }
        return ExecutionResult.ok((ObjectNode) Json.MAPPER.valueToTree(
                PropertyCatalogService.effective(root, optText(args, "profile", ""), overrides)));
    }

    private static ExecutionResult propertiesProfiles(ObjectNode args) {
        Path root = Path.of(optText(args, "projectDir", "."));
        return ExecutionResult.ok((ObjectNode) Json.MAPPER.valueToTree(PropertyCatalogService.profiles(root)));
    }

    private static ExecutionResult propertiesInitSecrets(ObjectNode args) {
        Path root = Path.of(optText(args, "projectDir", "."));
        return ExecutionResult.ok((ObjectNode) Json.MAPPER.valueToTree(PropertyCatalogService.initSecrets(root)));
    }

    private static ExecutionResult visualBaselinesList(ObjectNode args) {
        Path root = Path.of(optText(args, "projectDir", "."));
        List<VisualBaselinesManager.VisualDiffEntry> diffs = VisualBaselinesManager.listDiffs(root);
        ObjectNode out = Json.newObject();
        out.put("schemaVersion", "1.0");
        out.put("diffCount", diffs.size());
        out.set("diffs", Json.MAPPER.valueToTree(diffs));
        return ExecutionResult.ok(out);
    }

    private static ExecutionResult visualBaselinesResolve(ObjectNode args) {
        Path root = Path.of(optText(args, "projectDir", "."));
        String action = optText(args, "action", "accept");
        boolean all = args.path("all").asBoolean(false);
        List<String> keys = new ArrayList<>();
        if (args.has("keys") && args.get("keys").isArray()) {
            args.get("keys").forEach(k -> keys.add(k.asText("")));
        }
        return ExecutionResult.ok((ObjectNode) Json.MAPPER.valueToTree(
                VisualBaselinesManager.resolve(root, action, keys, all)));
    }

    private static ExecutionResult testCodeGuardrailsCheck(ObjectNode args) {
        String pathArg = optText(args, "path", "");
        GuardrailCheckResult res = pathArg.isBlank()
                ? GeneratedCodeGuardrails.check(optText(args, "code", ""))
                : GeneratedCodeGuardrails.checkPath(Path.of(pathArg));
        ObjectNode out = Json.newObject();
        out.put("schemaVersion", "1.0");
        out.put("language", optText(args, "language", "java"));
        out.put("passed", res.passed());
        out.set("violations", Json.MAPPER.valueToTree(res.violations()));
        return res.passed() ? ExecutionResult.ok(out) : ExecutionResult.assertionFailure(out);
    }

    private static ExecutionResult projectInitCi(ObjectNode args) {
        Path root = Path.of(optText(args, "projectDir", "."));
        List<String> browsers = new ArrayList<>();
        if (args.has("browsers") && args.get("browsers").isArray()) {
            args.get("browsers").forEach(b -> browsers.add(b.asText("")));
        }
        Map<String, Object> result = GithubWorkflowScaffolder.initCi(
                root,
                browsers,
                optText(args, "javaVersion", "25"),
                optText(args, "buildTool", "auto"),
                optText(args, "os", "ubuntu-latest"),
                args.path("overwrite").asBoolean(false));
        return ExecutionResult.ok((ObjectNode) Json.MAPPER.valueToTree(result));
    }

    private static byte[] readStreamQuietly(InputStream in) {
        try (in) {
            return in.readAllBytes();
        } catch (IOException ex) {
            return new byte[0];
        }
    }

    private static String stripSqlCommentsAndLiterals(String sql) {
        String noBlockComments = sql.replaceAll("/\\*.*?\\*/", " ");
        String noLineComments = noBlockComments.replaceAll("--[^\\r\\n]*", " ");
        String noSingle = noLineComments.replaceAll("'[^']*'", " ");
        String noDouble = noSingle.replaceAll("\"[^\"]*\"", " ");
        return noDouble.replaceAll(";\\s*$", "");
    }

    private static void diffNodes(String path, JsonNode expected, JsonNode actual, boolean strict, List<String> diffs) {
        if (actual == null) {
            diffs.add(path + ": missing");
            return;
        }
        if (expected.isObject() && actual.isObject()) {
            expected.properties().forEach(e -> diffNodes(path + "." + e.getKey(), e.getValue(), actual.get(e.getKey()), strict, diffs));
            if (strict) {
                actual.properties().forEach(e -> {
                    if (!expected.has(e.getKey())) {
                        diffs.add(path + "." + e.getKey() + ": unexpected");
                    }
                });
            }
            return;
        }
        if (!expected.equals(actual)) {
            diffs.add(path + ": expected " + expected + " got " + actual);
        }
    }

    private static String sha256Hex(Path path) throws IOException {
        try {
            return HexFormat.of().formatHex(MessageDigest.getInstance("SHA-256").digest(Files.readAllBytes(path)));
        } catch (java.security.NoSuchAlgorithmException e) {
            throw new McpException("SHA-256 unavailable", e);
        }
    }

    private static String redact(String text) {
        if (text == null || text.isEmpty()) {
            return "";
        }
        String s = BEARER_PATTERN.matcher(text).replaceAll("Authorization: Bearer ***");
        return SECRET_PATTERN.matcher(s).replaceAll("$1=***");
    }

    private static String requireText(ObjectNode args, String field) {
        String val = optText(args, field, "");
        if (val.isBlank()) {
            throw new McpException("Missing required argument: " + field);
        }
        return val;
    }

    private static String optText(ObjectNode args, String field, String fallback) {
        JsonNode node = args.get(field);
        return (node == null || node.isNull()) ? fallback : node.asText();
    }

    public record ExecutionResult(int exitCode, ObjectNode payload) {
        static ExecutionResult ok(ObjectNode payload) {
            return new ExecutionResult(0, payload);
        }

        static ExecutionResult assertionFailure(ObjectNode payload) {
            return new ExecutionResult(1, payload);
        }

        static ExecutionResult usageError(String msg) {
            ObjectNode n = Json.newObject();
            n.put("error", msg);
            return new ExecutionResult(2, n);
        }

        static ExecutionResult envError(String msg) {
            ObjectNode n = Json.newObject();
            n.put("error", msg);
            return new ExecutionResult(3, n);
        }
    }
}
