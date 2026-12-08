package com.shaft.db;

import com.shaft.driver.SHAFT;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;
import org.mockito.Mockito;

import javax.sql.DataSource;
import java.sql.Connection;
import java.sql.Driver;
import java.sql.DriverManager;
import java.sql.DriverPropertyInfo;
import java.sql.PreparedStatement;
import java.sql.ResultSet;
import java.sql.ResultSetMetaData;
import java.sql.SQLFeatureNotSupportedException;
import java.util.Properties;
import java.util.logging.Logger;
import java.util.List;
import java.util.Map;
import java.util.Optional;

class ModernDatabaseActionsUnitTest {

    record AccountRow(int id, String email) {
    }

    @Test
    void embeddedDatabaseTypesAndFactoriesWorkCleanly() throws Exception {
        // assert-justified: JUnit and Mockito assertions verify parameterized SQL binding and typed mappers.
        Assertions.assertNotNull(DatabaseActions.DatabaseType.SQLITE);
        Assertions.assertNotNull(DatabaseActions.DatabaseType.H2);

        DataSource dataSource = Mockito.mock(DataSource.class);
        Connection connection = Mockito.mock(Connection.class);
        PreparedStatement statement = Mockito.mock(PreparedStatement.class);
        ResultSet resultSet = Mockito.mock(ResultSet.class);
        ResultSetMetaData metaData = Mockito.mock(ResultSetMetaData.class);

        Mockito.when(dataSource.getConnection()).thenReturn(connection);
        Mockito.when(connection.prepareStatement("SELECT id, email FROM accounts WHERE id = ?")).thenReturn(statement);
        Mockito.when(statement.executeQuery()).thenReturn(resultSet);
        Mockito.when(resultSet.getMetaData()).thenReturn(metaData);
        Mockito.when(metaData.getColumnCount()).thenReturn(2);
        Mockito.when(metaData.getColumnLabel(1)).thenReturn("id");
        Mockito.when(metaData.getColumnLabel(2)).thenReturn("email");
        Mockito.when(resultSet.next()).thenReturn(true, false);
        Mockito.when(resultSet.getObject(1)).thenReturn(9);
        Mockito.when(resultSet.getObject(2)).thenReturn("qa@shaft.dev");

        Assertions.assertNotNull(DatabaseActions.fromJdbcUrl("jdbc:h2:mem:test_url;DB_CLOSE_DELAY=-1", "", ""));
        Assertions.assertNotNull(SHAFT.DB.fromJdbcUrl("jdbc:h2:mem:test_url2;DB_CLOSE_DELAY=-1", "", ""));

        Driver fakeEmbeddedDriver = new Driver() {
            @Override
            public Connection connect(String url, Properties info) {
                return (url != null && (url.startsWith("jdbc:h2:mem:typed_h2_unit") || url.startsWith("jdbc:sqlite:app.db")))
                        ? connection
                        : null;
            }
            @Override public boolean acceptsURL(String url) { return url != null && (url.startsWith("jdbc:h2:mem:typed_h2_unit") || url.startsWith("jdbc:sqlite:app.db")); }
            @Override public DriverPropertyInfo[] getPropertyInfo(String url, Properties info) { return new DriverPropertyInfo[0]; }
            @Override public int getMajorVersion() { return 1; }
            @Override public int getMinorVersion() { return 0; }
            @Override public boolean jdbcCompliant() { return false; }
            @Override public Logger getParentLogger() throws SQLFeatureNotSupportedException { throw new SQLFeatureNotSupportedException(); }
        };
        Mockito.doThrow(new SQLFeatureNotSupportedException("setNetworkTimeout unsupported"))
                .when(connection).setNetworkTimeout(Mockito.any(), Mockito.anyInt());
        Mockito.when(resultSet.next()).thenReturn(true, false);
        Mockito.when(resultSet.getObject(1)).thenReturn("Lin");
        DriverManager.registerDriver(fakeEmbeddedDriver);
        try {
            SHAFT.DB h2Typed = SHAFT.DB.getInstance(
                    DatabaseActions.DatabaseType.H2, "", "", "mem:typed_h2_unit", "", "");
            Assertions.assertEquals("Lin", h2Typed.queryForScalar("SELECT id, email FROM accounts WHERE id = ?", String.class).orElse(""));
            SHAFT.DB sqliteTyped = SHAFT.DB.getInstance(
                    DatabaseActions.DatabaseType.SQLITE, null, null, "app.db", null, null);
            Mockito.when(resultSet.next()).thenReturn(true, false);
            Mockito.when(resultSet.getObject(1)).thenReturn("Ada");
            Assertions.assertEquals("Ada", sqliteTyped.queryForScalar("SELECT id, email FROM accounts WHERE id = ?", String.class).orElse(""));
        } finally {
            DriverManager.deregisterDriver(fakeEmbeddedDriver);
        }

        Mockito.when(resultSet.next()).thenReturn(true, false);
        Mockito.when(resultSet.getObject(1)).thenReturn(9);
        Mockito.when(resultSet.getObject(2)).thenReturn("qa@shaft.dev");

        SHAFT.DB db = SHAFT.DB.fromDataSource(dataSource);
        List<AccountRow> rows = db.queryForList(
                "SELECT id, email FROM accounts WHERE id = ?", AccountRow.class, 9);

        Mockito.verify(statement).setObject(1, 9);
        Assertions.assertEquals(List.of(new AccountRow(9, "qa@shaft.dev")), rows);

        Mockito.when(resultSet.next()).thenReturn(true, false);
        Mockito.when(resultSet.getObject(1)).thenReturn(9L);
        Optional<Long> scalar = db.queryForScalar(
                "SELECT id, email FROM accounts WHERE id = ?", Long.class, 9);
        Assertions.assertEquals(Optional.of(9L), scalar);

        Mockito.when(connection.prepareStatement("UPDATE accounts SET active = ? WHERE id = ?")).thenReturn(statement);
        Mockito.when(statement.executeUpdate()).thenReturn(1);
        int updated = db.execute("UPDATE accounts SET active = ? WHERE id = ?", true, 9);
        Assertions.assertEquals(1, updated);

        Mockito.when(resultSet.next()).thenReturn(true, false);
        Mockito.when(resultSet.getObject(1)).thenReturn(9);
        Mockito.when(resultSet.getObject(2)).thenReturn("qa@shaft.dev");
        List<Map<String, Object>> mapRows = db.queryForMapList("SELECT id, email FROM accounts WHERE id = ?", 9);
        Assertions.assertEquals("qa@shaft.dev", mapRows.get(0).get("email"));
    }
}
