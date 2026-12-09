package com.shaft.mcp;

import com.shaft.db.DatabaseActions.DatabaseType;
import org.jspecify.annotations.Nullable;
import org.springframework.ai.tool.annotation.Tool;
import org.springframework.ai.tool.annotation.ToolParam;
import org.springframework.stereotype.Service;
import tools.jackson.databind.ObjectMapper;

import java.sql.Connection;
import java.sql.DatabaseMetaData;
import java.sql.DriverManager;
import java.sql.PreparedStatement;
import java.sql.ResultSet;
import java.sql.ResultSetMetaData;
import java.sql.SQLException;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;

/**
 * First-class SHAFT JDBC database automation tools supporting PostgreSQL, MySQL, MSSQL, Oracle,
 * DB2, SQLite, H2, and custom JDBC URLs across stateful named sessions and stateless queries.
 */
@Service
public class DatabaseMcpService {
    private static final ObjectMapper MAPPER = new ObjectMapper();
    private static final int MAX_ROWS = 500;

    /** Opens a named JDBC connection inside the active MCP session. */
    @SuppressWarnings("PMD.ExcessiveParameterList") // MCP @Tool parameters define the flat JSON tool schema.
    @Tool(name = "db_connect", description = "opens a named JDBC connection inside the active session (PostgreSQL, MySQL, MSSQL, Oracle, DB2, SQLite, H2, or JDBC URL)")
    public Map<String, Object> connect(
            @ToolParam(required = false, description = "database dialect e.g. POSTGRES_SQL, MY_SQL, H2, SQLITE") String dialect,
            @ToolParam(required = false, description = "explicit JDBC URL (overrides host/port/dbName)") String jdbcUrl,
            @ToolParam(required = false, description = "database host") String host,
            @ToolParam(required = false, description = "database port") String port,
            @ToolParam(required = false, description = "database name or embedded file/mem name") String databaseName,
            @ToolParam(required = false, description = "database username") String username,
            @ToolParam(required = false, description = "database password (never logged)") String password,
            @ToolParam(required = false, description = "connection alias inside session (default 'default')") String connectionId,
            @ToolParam(required = false, description = "default read-only enforcement (default true)") Boolean readOnlyDefault,
            @ToolParam(required = false, description = "named MCP session ID") String sessionId) {
        return McpSessionRegistry.runInScope(sessionId, false, () -> {
            McpSessionContext session = McpSessionRegistry.currentSession();
            String connId = (connectionId == null || connectionId.isBlank()) ? "default" : connectionId.trim();
            String resolvedUrl = (jdbcUrl != null && !jdbcUrl.isBlank())
                    ? jdbcUrl.trim()
                    : buildJdbcUrl(parseDialect(dialect), host, port, databaseName);
            boolean readOnly = readOnlyDefault == null || readOnlyDefault;
            try {
                Connection connection = (username != null && !username.isBlank())
                        ? DriverManager.getConnection(resolvedUrl, username, resolveCredential(password))
                        : DriverManager.getConnection(resolvedUrl);
                connection.setReadOnly(readOnly);
                McpSessionContext.JdbcConnectionHandle handle = new McpSessionContext.JdbcConnectionHandle(
                        connId, resolvedUrl, dialect == null ? "" : dialect, readOnly, connection);
                session.putDbConnection(connId, handle);
                return Map.of(
                        "sessionId", session.sessionId,
                        "connectionId", connId,
                        "connected", true,
                        "readOnlyDefault", readOnly,
                        "product", safeProductName(connection));
            } catch (SQLException ex) {
                throw new IllegalStateException("Failed to open JDBC connection [" + connId + "]: " + ex.getMessage(), ex);
            }
        });
    }

    /** Executes a parameterized read-only SQL query and returns bounded rows as JSON maps. */
    @Tool(name = "db_query", description = "executes a parameterized read-only SQL query and returns bounded rows as JSON maps")
    public Map<String, Object> query(
            String sql,
            @ToolParam(required = false, description = "JSON array of positional SQL parameters") @Nullable String paramsJson,
            @ToolParam(required = false, description = "connection alias in session (default 'default')") @Nullable String connectionId,
            @ToolParam(required = false, description = "explicit one-off JDBC URL when no connection is cached") @Nullable String jdbcUrl,
            @ToolParam(required = false, description = "username for one-off connection") @Nullable String username,
            @ToolParam(required = false, description = "password for one-off connection") @Nullable String password,
            @ToolParam(required = false, description = "maximum rows to return (default 100)") @Nullable Integer limit,
            @ToolParam(required = false, description = "named MCP session ID") @Nullable String sessionId,
            @ToolParam(required = false, description = "stateless one-shot execution") @Nullable Boolean stateless) {
        return McpSessionRegistry.runInScope(sessionId, stateless, () -> {
            String trimmedSql = requireSelectOnly(sql);
            List<Object> params = parseParams(paramsJson);
            int maxRows = Math.max(1, Math.min(limit == null ? 100 : limit, MAX_ROWS));
            McpSessionContext session = McpSessionRegistry.currentSession();
            return queryWithSessionConnection(session, connectionId, jdbcUrl, username, password, trimmedSql, params, maxRows);
        });
    }

    private Map<String, Object> queryWithSessionConnection(
            McpSessionContext session, @Nullable String connectionId, @Nullable String jdbcUrl,
            @Nullable String username, @Nullable String password, String trimmedSql, List<Object> params, int maxRows) {
        McpSessionContext.JdbcConnectionHandle handle = session.dbConnection(connectionId);
        Connection conn = handle == null ? null : handle.connection();
        boolean temporary = false;
        try {
            if (conn == null || conn.isClosed()) {
                conn = openTemporaryReadOnlyConnection(connectionId, jdbcUrl, username, password);
                temporary = true;
            }
            List<Map<String, Object>> rows = runReadOnlySelect(conn, trimmedSql, params, maxRows, temporary);
            return Map.of("sessionId", session.sessionId, "rowCount", rows.size(), "rows", rows);
        } catch (SQLException ex) {
            throw new IllegalStateException("SQL query failed: " + ex.getMessage(), ex);
        } finally {
            closeQuietly(temporary ? conn : null);
        }
    }

    private static Connection openTemporaryReadOnlyConnection(
            @Nullable String connectionId, @Nullable String jdbcUrl, @Nullable String username, @Nullable String password) throws SQLException {
        if (jdbcUrl == null || jdbcUrl.isBlank()) {
            throw new IllegalStateException("No active DB connection [" + (connectionId == null ? "default" : connectionId)
                    + "]. Call db_connect first or supply jdbcUrl.");
        }
        Connection conn = (username != null && !username.isBlank())
                ? DriverManager.getConnection(jdbcUrl.trim(), username, resolveCredential(password))
                : DriverManager.getConnection(jdbcUrl.trim());
        conn.setReadOnly(true);
        return conn;
    }

    private static String resolveCredential(@Nullable String credential) {
        return credential == null ? "" : credential;
    }

    private static List<Map<String, Object>> runReadOnlySelect(
            Connection conn, String sql, List<Object> params, int maxRows, boolean temporary) throws SQLException {
        boolean previousReadOnly = conn.isReadOnly();
        if (!previousReadOnly) {
            conn.setReadOnly(true);
        }
        try {
            return executeSelect(conn, sql, params, maxRows);
        } finally {
            if (!temporary && !previousReadOnly) {
                conn.setReadOnly(false);
            }
        }
    }

    @SuppressWarnings("EmptyCatch")
    private static void closeQuietly(@Nullable Connection conn) {
        if (conn == null) {
            return;
        }
        try {
            conn.close();
        } catch (SQLException ignored) {
            // Best-effort cleanup; connection is already being discarded.
        }
    }

    /** Executes parameterized DML or DDL inside a transaction when {@code allowWrite=true}. */
    @Tool(name = "db_execute", description = "executes parameterized DML or DDL inside a transaction (requires allowWrite=true; supports rollbackDryRun)")
    public Map<String, Object> executeWrite(
            String sql,
            Boolean allowWrite,
            @ToolParam(required = false, description = "JSON array of positional SQL parameters") String paramsJson,
            @ToolParam(required = false, description = "rollback instead of committing after measuring affected rows") Boolean rollbackDryRun,
            @ToolParam(required = false, description = "connection alias in session (default 'default')") String connectionId,
            @ToolParam(required = false, description = "named MCP session ID") String sessionId) {
        if (!Boolean.TRUE.equals(allowWrite)) {
            throw new IllegalArgumentException("db_execute refuses mutations unless allowWrite=true is explicitly supplied.");
        }
        return McpSessionRegistry.runInScope(sessionId, false, () -> {
            McpSessionContext session = McpSessionRegistry.currentSession();
            McpSessionContext.JdbcConnectionHandle handle = session.dbConnection(connectionId);
            if (handle == null || handle.connection() == null) {
                throw new IllegalStateException("No active DB connection; call db_connect first.");
            }
            Connection conn = handle.connection();
            List<Object> params = parseParams(paramsJson);
            boolean dryRun = Boolean.TRUE.equals(rollbackDryRun);
            try {
                boolean prevAutoCommit = conn.getAutoCommit();
                boolean prevReadOnly = conn.isReadOnly();
                conn.setReadOnly(false);
                conn.setAutoCommit(false);
                try (PreparedStatement stmt = conn.prepareStatement(sql)) {
                    bindParams(stmt, params);
                    int updated = stmt.executeUpdate();
                    if (dryRun) {
                        conn.rollback();
                    } else {
                        conn.commit();
                    }
                    return Map.of(
                            "sessionId", session.sessionId,
                            "affectedRows", updated,
                            "rolledBack", dryRun,
                            "committed", !dryRun);
                } catch (SQLException ex) {
                    conn.rollback();
                    throw ex;
                } finally {
                    conn.setAutoCommit(prevAutoCommit);
                    conn.setReadOnly(prevReadOnly);
                }
            } catch (SQLException ex) {
                throw new IllegalStateException("db_execute failed: " + ex.getMessage(), ex);
            }
        });
    }

    /** Introspects tables and column metadata via JDBC {@link DatabaseMetaData} for the active connection. */
    @Tool(name = "db_inspect_schema", description = "introspects tables and column metadata via JDBC DatabaseMetaData for the active connection")
    public Map<String, Object> inspectSchema(
            @ToolParam(required = false, description = "optional table name filter (LIKE pattern)") String tablePattern,
            @ToolParam(required = false, description = "connection alias in session (default 'default')") String connectionId,
            @ToolParam(required = false, description = "named MCP session ID") String sessionId) {
        return McpSessionRegistry.runInScope(sessionId, false, () -> {
            McpSessionContext.JdbcConnectionHandle handle = McpSessionRegistry.currentSession().dbConnection(connectionId);
            if (handle == null || handle.connection() == null) {
                throw new IllegalStateException("No active DB connection; call db_connect first.");
            }
            List<Map<String, Object>> tables = new ArrayList<>();
            try {
                DatabaseMetaData meta = handle.connection().getMetaData();
                String pattern = (tablePattern == null || tablePattern.isBlank()) ? "%" : tablePattern.trim();
                try (ResultSet rs = meta.getTables(null, null, pattern, new String[]{"TABLE", "VIEW"})) {
                    while (rs.next() && tables.size() < 100) {
                        String tableName = rs.getString("TABLE_NAME");
                        List<Map<String, String>> columns = new ArrayList<>();
                        try (ResultSet cols = meta.getColumns(null, null, tableName, "%")) {
                            while (cols.next() && columns.size() < 100) {
                                columns.add(Map.of(
                                        "name", String.valueOf(cols.getString("COLUMN_NAME")),
                                        "type", String.valueOf(cols.getString("TYPE_NAME")),
                                        "nullable", cols.getInt("NULLABLE") == DatabaseMetaData.columnNullable ? "true" : "false"));
                            }
                        }
                        tables.add(Map.of("table", tableName, "columns", columns));
                    }
                }
                return Map.of("connectionId", handle.connectionId(), "tableCount", tables.size(), "tables", tables);
            } catch (SQLException ex) {
                throw new IllegalStateException("db_inspect_schema failed: " + ex.getMessage(), ex);
            }
        });
    }

    /** Runs a parameterized read-only query and verifies expected row count or scalar value. */
    @Tool(name = "db_assert_query", description = "runs a parameterized read-only query and verifies expected rowCount or first-row scalar value")
    public Map<String, Object> assertQuery(
            String sql,
            @ToolParam(required = false, description = "JSON array of SQL parameters") @Nullable String paramsJson,
            @ToolParam(required = false, description = "expected exact row count") @Nullable Integer expectedRowCount,
            @ToolParam(required = false, description = "expected string value in first row/first column (or columnName)") @Nullable String expectedScalar,
            @ToolParam(required = false, description = "optional column name for scalar check") @Nullable String columnName,
            @ToolParam(required = false, description = "connection alias in session (default 'default')") @Nullable String connectionId,
            @ToolParam(required = false, description = "explicit one-off JDBC URL when stateless") @Nullable String jdbcUrl,
            @ToolParam(required = false, description = "named MCP session ID") @Nullable String sessionId,
            @ToolParam(required = false, description = "stateless one-shot execution") @Nullable Boolean stateless) {
        Map<String, Object> res = query(sql, paramsJson, connectionId, jdbcUrl, null, null, MAX_ROWS, sessionId, stateless);
        @SuppressWarnings("unchecked")
        List<Map<String, Object>> rawRows = (List<Map<String, Object>>) res.get("rows");
        List<Map<String, Object>> rows = rawRows == null ? List.of() : rawRows;
        List<String> failures = new ArrayList<>();
        if (expectedRowCount != null && rows.size() != expectedRowCount) {
            failures.add("Expected rowCount=" + expectedRowCount + " but got " + rows.size());
        }
        String actualScalar = null;
        if (expectedScalar != null) {
            if (rows.isEmpty()) {
                failures.add("Expected scalar '" + expectedScalar + "' but query returned 0 rows");
            } else {
                Map<String, Object> first = rows.get(0);
                Object val = (columnName != null && !columnName.isBlank())
                        ? first.get(columnName.trim())
                        : first.values().stream().findFirst().orElse(null);
                actualScalar = val == null ? null : String.valueOf(val);
                if (!expectedScalar.equals(actualScalar)) {
                    failures.add("Expected scalar '" + expectedScalar + "' but got '" + actualScalar + "'");
                }
            }
        }
        return Map.of(
                "passed", failures.isEmpty(),
                "rowCount", rows.size(),
                "actualScalar", actualScalar == null ? "" : actualScalar,
                "failures", failures);
    }

    /** Closes a named JDBC connection in the current MCP session. */
    @Tool(name = "db_disconnect", description = "closes a named JDBC connection in the current MCP session")
    public Map<String, Object> disconnect(
            @ToolParam(required = false, description = "connection alias (default 'default')") String connectionId,
            @ToolParam(required = false, description = "named MCP session ID") String sessionId) {
        return McpSessionRegistry.runInScope(sessionId, false, () -> {
            String key = (connectionId == null || connectionId.isBlank()) ? "default" : connectionId.trim();
            boolean closed = McpSessionRegistry.currentSession().removeDbConnection(key) != null;
            return Map.of("connectionId", key, "closed", closed);
        });
    }

    static String buildJdbcUrl(DatabaseType type, String host, String port, String dbName) {
        String h = (host == null || host.isBlank()) ? "localhost" : host.trim();
        String db = (dbName == null || dbName.isBlank()) ? "test" : dbName.trim();
        return switch (type) {
            case POSTGRES_SQL -> "jdbc:postgresql://" + h + ":" + orDefault(port, "5432") + "/" + db;
            case MY_SQL -> "jdbc:mysql://" + h + ":" + orDefault(port, "3306") + "/" + db;
            case SQL_SERVER -> "jdbc:sqlserver://" + h + ":" + orDefault(port, "1433") + ";databaseName=" + db;
            case ORACLE -> "jdbc:oracle:thin:@" + h + ":" + orDefault(port, "1521") + ":" + db;
            case ORACLE_SERVICE_NAME -> "jdbc:oracle:thin:@//" + h + ":" + orDefault(port, "1521") + "/" + db;
            case IBM_DB2 -> "jdbc:db2://" + h + ":" + orDefault(port, "50000") + "/" + db;
            case SQLITE -> db.startsWith("jdbc:") ? db : "jdbc:sqlite:" + db;
            case H2 -> db.startsWith("jdbc:") ? db : "jdbc:h2:mem:" + db + ";DB_CLOSE_DELAY=-1";
        };
    }

    private static DatabaseType parseDialect(String dialect) {
        if (dialect == null || dialect.isBlank()) {
            return DatabaseType.H2;
        }
        String norm = dialect.trim().toUpperCase(Locale.ROOT).replace("-", "_");
        if ("POSTGRESQL".equals(norm) || "POSTGRES".equals(norm)) {
            return DatabaseType.POSTGRES_SQL;
        }
        if ("MYSQL".equals(norm)) {
            return DatabaseType.MY_SQL;
        }
        if ("MSSQL".equals(norm) || "SQLSERVER".equals(norm)) {
            return DatabaseType.SQL_SERVER;
        }
        if ("DB2".equals(norm)) {
            return DatabaseType.IBM_DB2;
        }
        return DatabaseType.valueOf(norm);
    }

    private static String requireSelectOnly(String sql) {
        if (sql == null || sql.isBlank()) {
            throw new IllegalArgumentException("SQL query must not be blank.");
        }
        String trimmed = sql.trim();
        String stripped = stripQuotedAndComments(trimmed);
        if (stripped.contains(";")) {
            throw new IllegalArgumentException("Stacked SQL statements are rejected by read-only db_query.");
        }
        String upper = stripped.trim().toUpperCase(Locale.ROOT);
        if (!upper.startsWith("SELECT") && !upper.startsWith("WITH") && !upper.startsWith("SHOW")
                && !upper.startsWith("PRAGMA") && !upper.startsWith("EXPLAIN")) {
            throw new IllegalArgumentException("db_query allows read-only SELECT/WITH/SHOW/PRAGMA/EXPLAIN queries only; use db_execute with allowWrite=true for mutations.");
        }
        if (containsWriteKeyword(upper)) {
            throw new IllegalArgumentException("Write or DDL keywords inside CTE/subquery are rejected by read-only db_query.");
        }
        return trimmed;
    }

    private static boolean containsWriteKeyword(String upperSql) {
        return upperSql.matches("(?s).*\\b(INSERT|UPDATE|DELETE|DROP|ALTER|TRUNCATE|CREATE|MERGE|REPLACE|CALL|EXEC|EXECUTE|GRANT|REVOKE|COPY|VACUUM)\\b.*");
    }

    private static String stripQuotedAndComments(String sql) {
        StringBuilder out = new StringBuilder(sql.length());
        int i = 0;
        while (i < sql.length()) {
            char c = sql.charAt(i);
            char next = i + 1 < sql.length() ? sql.charAt(i + 1) : '\0';
            if (c == '-' && next == '-') {
                i = skipToNewline(sql, i);
                out.append(' ');
            } else if (c == '/' && next == '*') {
                i = skipBlockComment(sql, i);
                out.append(' ');
            } else if (c == '\'' || c == '"') {
                i = skipQuotedToken(sql, i, c);
                out.append(' ');
            } else {
                out.append(c);
                i++;
            }
        }
        return out.toString().replaceAll(";\\s*$", "");
    }

    private static int skipToNewline(String sql, int start) {
        int i = start + 2;
        while (i < sql.length() && sql.charAt(i) != '\n') {
            i++;
        }
        return i;
    }

    private static int skipBlockComment(String sql, int start) {
        int close = sql.indexOf("*/", start + 2);
        return close < 0 ? sql.length() : close + 2;
    }

    private static int skipQuotedToken(String sql, int start, char quote) {
        int i = start + 1;
        while (i < sql.length() && sql.charAt(i) != quote) {
            i++;
        }
        return i < sql.length() ? i + 1 : i;
    }

    private static List<Map<String, Object>> executeSelect(Connection conn, String sql, List<Object> params, int limit)
            throws SQLException {
        List<Map<String, Object>> rows = new ArrayList<>();
        try (PreparedStatement stmt = conn.prepareStatement(sql)) {
            bindParams(stmt, params);
            stmt.setMaxRows(limit);
            try (ResultSet rs = stmt.executeQuery()) {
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
        }
        return rows;
    }

    private static void bindParams(PreparedStatement stmt, List<Object> params) throws SQLException {
        for (int i = 0; i < params.size(); i++) {
            stmt.setObject(i + 1, params.get(i));
        }
    }

    @SuppressWarnings("unchecked")
    private static List<Object> parseParams(String paramsJson) {
        if (paramsJson == null || paramsJson.isBlank()) {
            return List.of();
        }
        return MAPPER.readValue(paramsJson, List.class);
    }

    private static String safeProductName(Connection connection) {
        try {
            return connection.getMetaData().getDatabaseProductName();
        } catch (SQLException ignored) {
            return "unknown";
        }
    }

    private static String orDefault(String value, String fallback) {
        return value == null || value.isBlank() ? fallback : value.trim();
    }
}
