package com.shaft.db;

import com.shaft.tools.io.internal.CheckpointStatus;
import com.shaft.driver.SHAFT;
import com.shaft.tools.io.ReportManager;
import com.shaft.tools.io.internal.FailureReporter;
import com.shaft.tools.io.internal.ReportManagerHelper;

import javax.sql.DataSource;
import javax.sql.rowset.CachedRowSet;
import javax.sql.rowset.RowSetProvider;
import java.lang.reflect.Constructor;
import java.lang.reflect.RecordComponent;
import java.sql.*;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.concurrent.Executors;
import tools.jackson.databind.json.JsonMapper;

/**
 * Manages database connections and query execution for supported relational
 * database systems.
 *
 * <p>Supports MySQL, SQL Server, PostgreSQL, Oracle (SID or service name),
 * and IBM DB2 via JDBC. Provides methods for executing SELECT queries and
 * retrieving results as {@link ResultSet} objects.
 *
 * <p>Thread safety: Each instance maintains per-thread result sets via
 * {@link ThreadLocal} to support parallel test execution.
 *
 * <p><b>Usage example:</b>
 * <pre>{@code
 * SHAFT.DB db = new SHAFT.DB(DatabaseActions.DatabaseType.MY_SQL,
 *         "localhost", "3306", "testdb", "user", "pass");
 * ResultSet rs = db.executeSelectQuery("SELECT * FROM users");
 * }</pre>
 *
 * @see com.shaft.driver.SHAFT.DB
 */
@SuppressWarnings("unused")
public class DatabaseActions {
    private static final JsonMapper DB_MAPPER = JsonMapper.builder().build();
    private final ThreadLocal<ResultSet> resultSetThreadLocal = new ThreadLocal<>();
    private final ThreadLocal<Integer> rowCountThreadLocal = new ThreadLocal<>();
    private DatabaseType dbType;
    private String dbServerIP;
    private String dbPort;
    private String dbName;
    private String username;
    private String dbCredential;
    private String customConnectionString = "";
    private DataSource dataSource;

    /**
     * This constructor is used for initializing the database variables that are
     * needed to create new connections and perform queries
     *
     * @param databaseType database type that you want to connect with:
     *                     DatabaseType.MY_SQL ,SQL_SERVER,POSTGRES_SQL.
     * @param ip           IP address that has database installation that we need to
     *                     connect to (e.g. 72.55.136.25)
     * @param port         port of database installation on the server (e.g. 3306)
     * @param name         database name that you need to connect to
     * @param username     database username
     * @param password     password of database user
     */
    public DatabaseActions(DatabaseType databaseType, String ip, String port, String name, String username,
                           String password) {
        boolean embedded = databaseType == DatabaseType.SQLITE || databaseType == DatabaseType.H2;
        String safeIp = Objects.toString(ip, "");
        String safePort = Objects.toString(port, "");
        String safeName = Objects.toString(name, "");
        String safeUser = Objects.toString(username, "");
        String secretValue = Objects.toString(password, "");
        boolean valid = embedded
                ? !safeName.isEmpty()
                : (!safeIp.isEmpty() && !safePort.isEmpty() && !safeName.isEmpty()
                        && !safeUser.isEmpty() && !secretValue.isEmpty());
        if (valid) {
            this.dbType = databaseType;
            this.dbServerIP = safeIp;
            this.dbPort = safePort;
            this.dbName = safeName;
            this.username = safeUser;
            this.dbCredential = secretValue;
        } else {
            failAction(String.format(
                    "Database Type: \"%s\", IP: \"%s\", Port: \"%s\", Name: \"%s\", Username: \"%s\", %s: \"%s\"",
                    databaseType, safeIp, safePort, safeName, safeUser, "Password", maskSecret(secretValue)));
        }
    }

    /**
     * This constructor is used for initializing the database variables that are
     * needed to create new connections and perform queries
     *
     * @param customConnectionString custom database connection string ex: "jdbc:oracle:thin:@dbServerIP:dbPort:dbName"
     */
    public DatabaseActions(String customConnectionString) {
        if (!"".equals(customConnectionString)) {
            this.customConnectionString = customConnectionString;
        } else {
            failAction("Custom Connection String: \"" + customConnectionString + "\"");
        }
    }

    /**
     * Creates a database actions instance backed by an explicit JDBC URL and optional credentials.
     *
     * @param jdbcUrl  full JDBC URL (for example Testcontainers, H2, or SQLite)
     * @param username optional JDBC username
     * @param password optional JDBC password
     */
    public DatabaseActions(String jdbcUrl, String username, String password) {
        this(Objects.requireNonNull(jdbcUrl, "jdbcUrl"));
        this.username = username;
        this.dbCredential = password;
    }

    /**
     * Creates a database actions instance backed directly by a {@link DataSource}.
     *
     * @param dataSource pooled or embedded JDBC data source
     */
    public DatabaseActions(DataSource dataSource) {
        this.dataSource = Objects.requireNonNull(dataSource, "dataSource");
    }

    /** Creates a {@link DatabaseActions} instance from an arbitrary JDBC URL and optional credentials. */
    public static DatabaseActions fromJdbcUrl(String jdbcUrl, String username, String password) {
        return new DatabaseActions(jdbcUrl, username, password);
    }

    /** Creates a {@link DatabaseActions} instance from an existing JDBC {@link DataSource}. */
    public static DatabaseActions fromDataSource(DataSource dataSource) {
        return new DatabaseActions(dataSource);
    }

    /**
     * Creates a database actions instance using structured connection parameters.
     *
     * @param databaseType the target database type
     * @param ip the database server host or IP address
     * @param port the database server port
     * @param name the target database name
     * @param username the database username
     * @param password the database password
     * @return a configured database actions instance
     */
    public static DatabaseActions getInstance(DatabaseType databaseType, String ip, String port, String name, String username,
                                              String password) {
        return new DatabaseActions(databaseType, ip, port, name, username, password);
    }

    /**
     * Creates a database actions instance using a raw JDBC connection string.
     *
     * @param customConnectionString full JDBC connection string
     * @return a configured database actions instance
     */
    public static DatabaseActions getInstance(String customConnectionString) {
        return new DatabaseActions(customConnectionString);
    }

    /**
     * Returns a string representation of the provided resultSet object
     *
     * @param resultSet the object returned as a result of performing a certain
     *                  database query
     * @return a string value which represents the provided resultSet object
     */
    public static String getResult(ResultSet resultSet) {
        var resultSetString = getResultStringValue(resultSet, false);
        passAction();
        return resultSetString;
    }

    private static void failAction(String actionName, String testData, Exception... rootCauseException) {
        Exception cause = getRootCauseException(testData, rootCauseException);
        String message = reportActionResult(actionName, testData, null, false, cause);
        FailureReporter.fail(DatabaseActions.class, message, cause);
    }

    private static Exception getRootCauseException(String testData, Exception... rootCauseException) {
        if (rootCauseException != null && rootCauseException.length > 0 && rootCauseException[0] != null) {
            return rootCauseException[0];
        }
        return new IllegalStateException(testData == null || testData.isBlank() ? "Database action failed." : testData);
    }

    /**
     * Returns a string value which represents the data of the target row
     *
     * @param resultSet      the object returned as a result of performing a certain
     *                       database query
     * @param columnName     the name of the column holding the knownCellValue
     * @param knownCellValue a value that the engine searches for under the
     *                       specified columnName, when that value is found, the row
     *                       that contains it is read and added to the returned
     *                       string
     * @return a string value which represents the data of the target row
     */
    public static String getRow(ResultSet resultSet, String columnName, String knownCellValue) {
        String reportMessage = "Column Name: \"" + columnName + "\" | Cell Content: \"" + knownCellValue + "\"";
        var str = new StringBuilder();
        var foundRow = false;

        try {
            resultSet.beforeFirst();
            if (resultSet.last()) {
                int columnsCount = resultSet.getMetaData().getColumnCount();
                int lastRowID = resultSet.getRow();
                int targetColumnID = resultSet.findColumn(columnName);

                // read table data
                for (var i = 1; i <= lastRowID; i++) {
                    resultSet.absolute(i);
                    if (String.valueOf(resultSet.getString(targetColumnID)).trim().equals(knownCellValue.trim())) {
                        for (var j = 1; j <= columnsCount; j++) {
                            str.append(resultSet.getString(j)).append("\t");
                        }
                        str.append("\n");
                        foundRow = true;
                    }
                }
            }
        } catch (SQLException | NullPointerException rootCauseException) {
            failAction(reportMessage, rootCauseException);
        }
        if (Boolean.TRUE.equals(foundRow)) {
            passAction(reportMessage);
        } else {
            failAction(reportMessage);
        }
        return str.toString().trim();
    }

    /**
     * Returns a string value which represents the data of the target column
     *
     * @param resultSet  the object returned as a result of performing a certain
     *                   database query
     * @param columnName the name of the target column that will be read
     * @return a string value which represents the data of the target column
     */
    public static String getColumn(ResultSet resultSet, String columnName) {
        var str = new StringBuilder();
        try {
            resultSet.beforeFirst();
            if (resultSet.last()) {
                int lastRowID = resultSet.getRow();
                int targetColumnID = resultSet.findColumn(columnName);

                // read table data
                for (var i = 1; i <= lastRowID; i++) {
                    resultSet.absolute(i);
                    str.append(resultSet.getString(targetColumnID)).append("\n");
                }
            }
        } catch (SQLException | NullPointerException rootCauseException) {
            failAction(rootCauseException);
        }
        passAction(columnName);
        return str.toString().trim();
    }

    /**
     * Returns the number of rows contained inside the provided resultSet
     *
     * @param resultSet the object returned as a result of performing a certain
     *                  database query
     * @return an integer value which represents the number of rows contained inside
     * the provided resultSet
     */
    public static int getRowCount(ResultSet resultSet) {
        var rowCount = 0;
        try {
            resultSet.beforeFirst();
            if (resultSet.last()) {
                rowCount = resultSet.getRow();
                resultSet.beforeFirst(); // reset pointer
            }
        } catch (SQLException rootCauseException) {
            failAction(rootCauseException);
        }
        passAction();
        return rowCount;
    }

    private static void passAction(String actionName, String testData, String queryResult) {
        reportActionResult(actionName, testData, queryResult, true);
    }

    private static void passAction(String testData, String queryResult) {
        String actionName = Thread.currentThread().getStackTrace()[2].getMethodName();
        passAction(actionName, testData, queryResult);
    }

    private static void passAction(String testData) {
        String actionName = Thread.currentThread().getStackTrace()[2].getMethodName();
        passAction(actionName, testData, null);
    }

    private static void passAction() {
        String actionName = Thread.currentThread().getStackTrace()[2].getMethodName();
        passAction(actionName, null, null);
    }

    private static void failAction(String testData, Exception... rootCauseException) {
        String actionName = Thread.currentThread().getStackTrace()[2].getMethodName();
        failAction(actionName, testData, rootCauseException);
    }

    private static void failAction(Exception... rootCauseException) {
        String actionName = Thread.currentThread().getStackTrace()[2].getMethodName();
        failAction(actionName, null, rootCauseException);
    }

    private static String reportActionResult(String actionName, String testData, String queryResult,
                                             Boolean passFailStatus, Exception... rootCauseException) {
        actionName = actionName.substring(0, 1).toUpperCase() + actionName.substring(1);
        String message;
        if (Boolean.TRUE.equals(passFailStatus)) {
            message = "Database action \"" + actionName + "\" completed.";
        } else {
            message = "Database action \"" + actionName + "\" failed.";
        }

        List<List<Object>> attachments = new ArrayList<>();
        if (testData != null && testData.length() >= 500) {
            List<Object> actualValueAttachment = Arrays.asList("Database Action Test Data - " + actionName,
                    "Actual Value", testData);
            attachments.add(actualValueAttachment);
        } else if (testData != null && !testData.isEmpty()) {
            message = message + " Input: \"" + testData + "\".";
        }

        if (queryResult != null && !queryResult.trim().isEmpty()) {
            attachments.add(Arrays.asList("Database Action Actual Result", "Query Result", queryResult));
        }

        if (rootCauseException != null && rootCauseException.length >= 1) {
            List<Object> actualValueAttachment = Arrays.asList("Database Action Exception - " + actionName,
                    "Stacktrace", ReportManagerHelper.formatStackTraceToLogEntry(rootCauseException[0]));
            attachments.add(actualValueAttachment);
        }

        CheckpointStatus status = Boolean.TRUE.equals(passFailStatus) ? CheckpointStatus.PASS : CheckpointStatus.FAIL;
        if (!attachments.isEmpty()) {
            ReportManagerHelper.log(message, attachments, status);
        } else {
            ReportManagerHelper.log(message, null, status);
        }
        return message;
    }

    private static StringBuilder readColumnHeaders(ResultSet resultSet, boolean readColumnNames, int columnsCount)
            throws SQLException {
        var str = new StringBuilder();
        if (readColumnNames) {
            for (var i = 1; i <= columnsCount; i++) {
                str.append(resultSet.getMetaData().getColumnName(i));
                if (i != columnsCount) {
                    str.append("\t");
                }
            }
            str.append("\n");
        }
        return str;
    }

    private static StringBuilder readColumnData(ResultSet resultSet, int columnsCount, int lastRowID)
            throws SQLException {
        var str = new StringBuilder();
        for (var i = 1; i <= lastRowID; i++) {
            resultSet.absolute(i);
            for (var j = 1; j <= columnsCount; j++) {
                str.append(resultSet.getString(j));
                if (j != columnsCount) {
                    str.append("\t");
                }
            }
            str.append("\n");
        }
        return str;
    }

    private static String getResultStringValue(ResultSet resultSet, boolean readColumnNames) {
        var str = new StringBuilder();
        try {
            resultSet.beforeFirst();
            if (resultSet.last()) {
                int columnsCount = resultSet.getMetaData().getColumnCount();
                int lastRowID = resultSet.getRow();

                // read column headers
                str.append(readColumnHeaders(resultSet, readColumnNames, columnsCount));

                // read table data
                str.append(readColumnData(resultSet, columnsCount, lastRowID));
            }
        } catch (SQLException | NullPointerException rootCauseException) {
            failAction(rootCauseException);
        }
        return str.toString().trim();
    }

    /**
     * Returns the latest thread-local SELECT result as a text table.
     *
     * @return string representation of the latest result set
     */
    public String getResult() {
        return DatabaseActions.getResult(resultSetThreadLocal.get());
    }

    /**
     * Returns rows whose {@code columnName} matches {@code knownCellValue} from the latest result set.
     *
     * @param columnName the column used for matching
     * @param knownCellValue the expected cell value in the target column
     * @return tab-separated row data matching the requested value
     */
    public String getRow(String columnName, String knownCellValue) {
        return DatabaseActions.getRow(resultSetThreadLocal.get(), columnName, knownCellValue);
    }

    /**
     * Returns all values from a column in the latest thread-local result set.
     *
     * @param columnName the column to read
     * @return newline-separated values from the target column
     */
    public String getColumn(String columnName) {
        return DatabaseActions.getColumn(resultSetThreadLocal.get(), columnName);
    }

    /**
     * Returns the number of rows in the latest thread-local result set.
     *
     * @return row count for the latest executed query
     */
    public int getRowCount() {
        return rowCountThreadLocal.get();
    }

    private void setRowCountForSelectStatement(ResultSet resultSet) {
        var rowCount = 0;
        try {
            resultSet.beforeFirst();
            if (resultSet.last()) {
                rowCount = resultSet.getRow();
                resultSet.beforeFirst(); // reset pointer
            }
        } catch (SQLException rootCauseException) {
            failAction(rootCauseException);
        }
        rowCountThreadLocal.set(rowCount);
    }

    /**
     * Executes a SELECT statement and returns the result as a ResultSet object
     *
     * @param sql an SQL statement to be sent to the database, typically a static
     *            SQL SELECT statement
     * @return a ResultSet object that contains the data produced by the given
     * query; never null
     */
    public ResultSet executeSelectQuery(String sql) {
        ResultSet resultSet = null;
        try (var connection = createConnection()) {
            resultSet = createStatement(connection).executeQuery(sql);
            if (resultSet != null) {
                CachedRowSet crs = RowSetProvider.newFactory().createCachedRowSet();
                crs.populate(resultSet);
                resultSetThreadLocal.set(crs);
                setRowCountForSelectStatement(crs);
                passAction(getReportMessage("SELECT", sql), getResultStringValue(crs, true));
            } else {
                failAction("Null or no resultSet was returned from executing this query \"" + sql + "\"");
            }
        } catch (SQLException | NullPointerException rootCauseException) {
            failAction(getReportMessage("SELECT", sql), rootCauseException);
        }
        return resultSet;
    }

    /**
     * Executes any DML or DDL statement and returns the result as a ResultSet
     * object
     *
     * @param sql an SQL Data Manipulation Language (DML) statement, such as INSERT,
     *            UPDATE or DELETE; or an SQL statement that returns nothing, such
     *            as a DDL statement.
     * @return either (1) the row count for SQL Data Manipulation Language (DML)
     * statements or (2) 0 for SQL statements that return nothing
     */
    private int executeDataManipulationQueries(String sql, String queryType) {
        var affectedRows = 0;
        try (var connection = createConnection()) {
            affectedRows = createStatement(connection).executeUpdate(sql);
            passAction(sql);
        } catch (SQLException | NullPointerException rootCauseException) {
            failAction(getReportMessage(queryType, sql), rootCauseException);
        }
        rowCountThreadLocal.set(affectedRows);
        return affectedRows;
    }

    /**
     * Executes any DML or DDL statement and returns the result as a ResultSet
     * object
     *
     * @param sql an SQL Data Manipulation Language (DML) ;UPDATE statement,
     *            or an SQL statement that returns nothing, such
     *            as a DDL statement.
     * @return either (1) the row count for SQL Data Manipulation Language (DML)
     * statements or (2) 0 for SQL statements that return nothing
     */
    public int executeUpdateQuery(String sql) {
        return executeDataManipulationQueries(sql, "UPDATE");
    }

    /**
     * Executes a DDL statement (for example, CREATE/ALTER/DROP).
     *
     * @param sql the DDL SQL statement to execute
     */
    public void executeDDLStatement(String sql) {
        executeDataManipulationQueries(sql, "DDL");
    }

    /**
     * Executes any DML or DDL statement and returns the result as a ResultSet
     * object
     *
     * @param sql an SQL Data Manipulation Language (DML) ;INSERT statement,
     *            or an SQL statement that returns nothing, such
     *            as a DDL statement.
     * @return either (1) the row count for SQL Data Manipulation Language (DML)
     * statements or (2) 0 for SQL statements that return nothing
     */
    public int executeInsertQuery(String sql) {
        return executeDataManipulationQueries(sql, "INSERT");

    }

    /**
     * Executes any DML or DDL statement and returns the result as a ResultSet
     * object
     *
     * @param sql an SQL Data Manipulation Language (DML) ;DELETE statement,
     *            or an SQL statement that returns nothing, such
     *            as a DDL statement.
     * @return either (1) the row count for SQL Data Manipulation Language (DML)
     * statements or (2) 0 for SQL statements that return nothing
     */
    public int executeDeleteQuery(String sql) {
        return executeDataManipulationQueries(sql, "DELETE");
    }

    /**
     * Executes a parameterized {@code SELECT} prepared statement and returns a disconnected {@link ResultSet}.
     *
     * @param sql    parameterized SQL query containing {@code ?} placeholders
     * @param params ordered bind parameter values
     * @return populated {@link CachedRowSet}, or {@code null} on failure
     */
    public ResultSet select(String sql, Object... params) {
        CachedRowSet crs = null;
        try (var connection = createConnection();
             var statement = prepareStatement(connection, sql, params);
             var resultSet = statement.executeQuery()) {
            crs = RowSetProvider.newFactory().createCachedRowSet();
            crs.populate(resultSet);
            resultSetThreadLocal.set(crs);
            setRowCountForSelectStatement(crs);
            passAction(getReportMessage("SELECT", sql), getResultStringValue(crs, true));
        } catch (SQLException | NullPointerException rootCauseException) {
            failAction(getReportMessage("SELECT", sql), rootCauseException);
        }
        return crs;
    }

    /**
     * Executes a parameterized DML/DDL prepared statement and returns the affected row count.
     *
     * @param sql    parameterized SQL DML/DDL statement
     * @param params ordered bind parameter values
     * @return affected row count (or 0 for DDL)
     */
    public int execute(String sql, Object... params) {
        int affectedRows = 0;
        try (var connection = createConnection();
             var statement = prepareStatement(connection, sql, params)) {
            affectedRows = statement.executeUpdate();
            passAction(sql);
        } catch (SQLException | NullPointerException rootCauseException) {
            failAction(getReportMessage("EXECUTE", sql), rootCauseException);
        }
        rowCountThreadLocal.set(affectedRows);
        return affectedRows;
    }

    /**
     * Executes a parameterized {@code SELECT} query and returns rows as ordered column-label maps.
     *
     * @param sql    parameterized SQL query
     * @param params ordered bind parameters
     * @return immutable list of column-to-value maps preserving selection order
     */
    public List<Map<String, Object>> queryForMapList(String sql, Object... params) {
        List<Map<String, Object>> rows = new ArrayList<>();
        try (var connection = createConnection();
             var statement = prepareStatement(connection, sql, params);
             var resultSet = statement.executeQuery()) {
            ResultSetMetaData metaData = resultSet.getMetaData();
            int columnCount = metaData.getColumnCount();
            while (resultSet.next()) {
                Map<String, Object> row = new LinkedHashMap<>();
                for (int i = 1; i <= columnCount; i++) {
                    String label = metaData.getColumnLabel(i);
                    String name = (label == null || label.isEmpty()) ? metaData.getColumnName(i) : label;
                    row.put(name, resultSet.getObject(i));
                }
                rows.add(java.util.Collections.unmodifiableMap(row));
            }
            rowCountThreadLocal.set(rows.size());
            passAction(getReportMessage("SELECT", sql));
        } catch (SQLException | NullPointerException rootCauseException) {
            failAction(getReportMessage("SELECT", sql), rootCauseException);
        }
        return List.copyOf(rows);
    }

    /**
     * Executes a parameterized {@code SELECT} query and maps every row into a Java {@code record} or POJO.
     *
     * @param sql    parameterized SQL query
     * @param type   target Java record or Jackson-compatible bean type
     * @param params ordered bind parameters
     * @param <T>    mapped element type
     * @return immutable list of mapped instances
     */
    public <T> List<T> queryForList(String sql, Class<T> type, Object... params) {
        Objects.requireNonNull(type, "type");
        List<Map<String, Object>> rawRows = queryForMapList(sql, params);
        List<T> mapped = new ArrayList<>(rawRows.size());
        for (Map<String, Object> row : rawRows) {
            mapped.add(mapRow(row, type));
        }
        return List.copyOf(mapped);
    }

    /**
     * Executes a parameterized {@code SELECT} query returning at most one scalar cell value from row 1 column 1.
     *
     * @param sql    parameterized SQL query
     * @param type   target scalar Java type
     * @param params ordered bind parameters
     * @param <T>    scalar type
     * @return present value when at least one row exists and non-null, else empty
     */
    public <T> Optional<T> queryForScalar(String sql, Class<T> type, Object... params) {
        Objects.requireNonNull(type, "type");
        List<Map<String, Object>> rows = queryForMapList(sql, params);
        if (rows.isEmpty()) {
            return Optional.empty();
        }
        Map<String, Object> firstRow = rows.get(0);
        if (firstRow.isEmpty()) {
            return Optional.empty();
        }
        Object rawValue = firstRow.values().iterator().next();
        return Optional.ofNullable(coerceValue(rawValue, type));
    }

    private PreparedStatement prepareStatement(Connection connection, String sql, Object... params) throws SQLException {
        PreparedStatement statement = connection.prepareStatement(sql);
        try {
            statement.setQueryTimeout(SHAFT.Properties.timeouts.databaseQueryTimeout());
        } catch (SQLFeatureNotSupportedException ignored) {
            // Some embedded/mock JDBC drivers omit query timeouts.
        }
        if (params != null) {
            for (int i = 0; i < params.length; i++) {
                statement.setObject(i + 1, params[i]);
            }
        }
        return statement;
    }

    private static <T> T mapRow(Map<String, Object> row, Class<T> type) {
        if (type.isRecord()) {
            RecordComponent[] components = type.getRecordComponents();
            Map<String, Object> normalizedRow = new LinkedHashMap<>();
            row.forEach((key, value) -> normalizedRow.put(key.toLowerCase(Locale.ROOT), value));
            Object[] args = new Object[components.length];
            Class<?>[] paramTypes = new Class<?>[components.length];
            for (int i = 0; i < components.length; i++) {
                paramTypes[i] = components[i].getType();
                String componentName = components[i].getName().toLowerCase(Locale.ROOT);
                Object raw = row.containsKey(components[i].getName())
                        ? row.get(components[i].getName())
                        : normalizedRow.get(componentName);
                args[i] = coerceValue(raw, paramTypes[i]);
            }
            try {
                Constructor<T> ctor = type.getDeclaredConstructor(paramTypes);
                ctor.setAccessible(true);
                return ctor.newInstance(args);
            } catch (ReflectiveOperationException e) {
                throw new IllegalArgumentException("Failed to instantiate record " + type.getName() + " from row", e);
            }
        }
        return DB_MAPPER.convertValue(row, type);
    }

    @SuppressWarnings("unchecked")
    private static <T> T coerceValue(Object raw, Class<T> targetType) {
        if (raw == null || targetType.isInstance(raw)) {
            return (T) raw;
        }
        if (targetType == String.class) {
            return (T) String.valueOf(raw);
        }
        if (raw instanceof Number number) {
            if (targetType == int.class || targetType == Integer.class) {
                return (T) Integer.valueOf(number.intValue());
            }
            if (targetType == long.class || targetType == Long.class) {
                return (T) Long.valueOf(number.longValue());
            }
            if (targetType == double.class || targetType == Double.class) {
                return (T) Double.valueOf(number.doubleValue());
            }
        }
        return DB_MAPPER.convertValue(raw, targetType);
    }

    private Connection createConnection() throws SQLException {
        if (dataSource != null) {
            Connection pooled = (username != null && !username.isEmpty())
                    ? dataSource.getConnection(username, dbCredential)
                    : dataSource.getConnection();
            ReportManager.logDiscrete("Database connection created.");
            return pooled;
        }
        if (!this.customConnectionString.isEmpty()) {
            return openCustomConnection(this.customConnectionString);
        }
        return openTypedConnection(resolveTypedConnectionUrl());
    }

    private Connection openCustomConnection(String connectionString) {
        Connection connection = null;
        try {
            DriverManager.setLoginTimeout(SHAFT.Properties.timeouts.databaseLoginTimeout());
            connection = (username != null && !username.isEmpty())
                    ? DriverManager.getConnection(connectionString, username, dbCredential)
                    : DriverManager.getConnection(connectionString);
        } catch (SQLException rootCauseException) {
            failAction(connectionString, rootCauseException);
        }
        return requireCreatedConnection(connection, connectionString);
    }

    private Connection openTypedConnection(String connectionString) {
        Connection connection = null;
        try {
            DriverManager.setLoginTimeout(SHAFT.Properties.timeouts.databaseLoginTimeout());
            boolean hasUser = username != null && !username.isEmpty();
            connection = hasUser
                    ? DriverManager.getConnection(connectionString, username, dbCredential)
                    : DriverManager.getConnection(connectionString);
            if (dbType != DatabaseType.MY_SQL && dbType != DatabaseType.POSTGRES_SQL
                    && dbType != DatabaseType.SQLITE && dbType != DatabaseType.H2) {
                var timeoutExecutor = Executors.newSingleThreadExecutor(r -> {
                    Thread t = new Thread(r, "shaft-db-network-timeout");
                    t.setDaemon(true);
                    return t;
                });
                try {
                    connection.setNetworkTimeout(timeoutExecutor,
                            SHAFT.Properties.timeouts.databaseNetworkTimeout() * 60000);
                } catch (SQLFeatureNotSupportedException ignored) {
                    // Drivers without JDBC 4.1 setNetworkTimeout support
                } finally {
                    timeoutExecutor.shutdown();
                }
            }
        } catch (SQLException rootCauseException) {
            failAction(connectionString, rootCauseException);
        }
        return requireCreatedConnection(connection, connectionString);
    }

    private String resolveTypedConnectionUrl() {
        return switch (dbType) {
            case MY_SQL -> "jdbc:mysql://" + dbServerIP + ":" + dbPort + "/" + dbName;
            case SQL_SERVER -> "jdbc:sqlserver://" + dbServerIP + ":" + dbPort + ";databaseName=" + dbName;
            case POSTGRES_SQL -> "jdbc:postgresql://" + dbServerIP + ":" + dbPort + "/" + dbName;
            case ORACLE -> "jdbc:oracle:thin:@" + dbServerIP + ":" + dbPort + ":" + dbName;
            case ORACLE_SERVICE_NAME -> "jdbc:oracle:thin:@" + dbServerIP + ":" + dbPort + "/" + dbName;
            case IBM_DB2 -> "jdbc:db2://" + dbServerIP + ":" + dbPort + "/" + dbName;
            case SQLITE -> "jdbc:sqlite:" + dbName;
            case H2 -> (dbServerIP == null || dbServerIP.isEmpty())
                    ? "jdbc:h2:" + dbName
                    : "jdbc:h2:tcp://" + dbServerIP + ":" + dbPort + "/" + dbName;
        };
    }

    private Connection requireCreatedConnection(Connection connection, String connectionString) {
        if (connection != null) {
            ReportManager.logDiscrete("Database connection created.");
            return connection;
        }
        failAction("Could not create a database connection with this connection string \"" + connectionString
                + "\" due to an unhandled exception.");
        return null;
    }

    private Statement createStatement(Connection connection) {
        Statement statement = null;
        try {
            statement = connection.createStatement(ResultSet.TYPE_SCROLL_INSENSITIVE, ResultSet.CONCUR_READ_ONLY);
            // https://www.tutorialspoint.com/jdbc/jdbc-result-sets.htm
            statement.setQueryTimeout(SHAFT.Properties.timeouts.databaseQueryTimeout());
        } catch (SQLFeatureNotSupportedException rootCauseException) {
            if (!rootCauseException.getMessage().contains("org.postgresql.jdbc4.Jdbc4Statement.setQueryTimeout")) {
                failAction(connection.toString(), rootCauseException);
            }
        } catch (SQLException rootCauseException) {
            failAction(connection.toString(), rootCauseException);
        }

        if (statement != null) {
            ReportManager.logDiscrete("Database statement created.");
        } else {
            failAction("Could not create a database statement with this connection \"" + connection
                    + "\" due to an unhandled exception.");
        }

        return statement;
    }

    private String getReportMessage(String queryType, String query) {
        if (!"".equals(customConnectionString)) {
            return customConnectionString.replaceAll("Password=([^;]+)", "Password=*****")
                    .replaceAll("User=([^;]+)", "User=****");

        } else {
            return String.format(
                    "Database Type: \"%s\"| Server: \"%s:%s\"| Name: \"%s\"| Username: \"%s\"| %s: \"%s\"| Query Type: \"%s\"| Query: \"%s\"",
                    dbType, dbServerIP, dbPort, dbName, username, "Password", maskSecret(dbCredential), queryType, query);
        }
    }

    private static String maskSecret(String value) {
        return value == null ? "" : value.replaceAll(".", "*");
    }

    /**
     * Supported relational database engines for JDBC connection construction.
     */
    public enum DatabaseType {
        /** MySQL database type. */
        MY_SQL,
        /** Microsoft SQL Server database type. */
        SQL_SERVER,
        /** PostgreSQL database type. */
        POSTGRES_SQL,
        /** Oracle database type using SID notation. */
        ORACLE,
        /** Oracle database type using service-name notation. */
        ORACLE_SERVICE_NAME,
        /** IBM DB2 database type. */
        IBM_DB2,
        /** Embedded or file-backed SQLite database type. */
        SQLITE,
        /** Embedded or server-mode H2 database type. */
        H2
    }

    /**
     * Removes all thread-local state held by this instance, preventing memory leaks
     * in long-running or parallel test environments. Call this in teardown methods
     * (e.g., {@code @AfterMethod}) after all database interactions are complete.
     */
    public void cleanup() {
        resultSetThreadLocal.remove();
        rowCountThreadLocal.remove();
    }

}
