package com.shaft.tools.io;

import com.shaft.properties.internal.PropertiesHelper;
import com.shaft.tools.internal.support.JavaHelper;
import com.shaft.tools.io.internal.FailureReporter;
import org.apache.commons.csv.CSVFormat;
import org.apache.commons.csv.CSVParser;
import org.apache.commons.csv.CSVRecord;
import org.apache.logging.log4j.Level;

import java.io.FileReader;
import java.io.IOException;
import java.util.*;

/**
 * Reads and parses CSV test-data files using Apache Commons CSV.
 *
 * <p>Provides row-based and column-based access to CSV data.
 * Files are resolved relative to the project's test data directory.
 *
 * <p><b>Usage example:</b>
 * <pre>{@code
 * SHAFT.TestData.CSV data = new SHAFT.TestData.CSV("users.csv");
 * String value = data.getCellData("username", 1);
 * }</pre>
 *
 * @see com.shaft.driver.SHAFT.TestData.CSV
 */
@SuppressWarnings("unused")
public class CSVFileManager {
    private FileReader reader;
    private List<String[]> rows;
    private Map<String, List<String>> ColumnWithRows;
    private CSVParser records;
    private String csvFilePath;
    private FileReader RowReader;
    private Iterable<CSVRecord> RowRecords;


    /**
     * Creates a new instance of the test data CSV reader using the target CSV
     * file path
     *
     * @param csvFilePath target test data CSV file path
     */
    public CSVFileManager(String csvFilePath) {
        PropertiesHelper.ensurePropertiesInitialized();
        initializeVariables();
        csvFilePath = JavaHelper.appendTestDataToRelativePath(csvFilePath);
        this.csvFilePath = csvFilePath;
        try {
            reader = new FileReader(csvFilePath);
            records = CSVFormat.DEFAULT.withFirstRecordAsHeader().parse(reader);
            RowReader = new FileReader(csvFilePath);
            RowRecords = CSVFormat.DEFAULT.withFirstRecordAsHeader().parse(RowReader);
            ReportManager.logDiscrete("Reading CSV test data from \"" + this.csvFilePath + "\".", Level.DEBUG);
        } catch (IOException | OutOfMemoryError e) {
            FailureReporter.fail(this.getClass(), "Could not find the desired file \"" + this.csvFilePath + "\".", e);
            ReportManager.logDiscrete("Could not find the desired file \"" + this.csvFilePath + "\".", Level.ERROR);
        }

    }

    /**
     * Retrieves all rows from the CSV file as a list of string arrays.
     * Each row is represented as an array of strings.
     *
     * <p>The underlying CSV parser is a one-shot iterable, so the parsed rows are
     * cached on first read and returned on subsequent calls.
     *
     * @return a list of string arrays, where each array represents a row in the CSV file.
     */
    public List<String[]> getRows() {
        if (rows != null) {
            return rows;
        }
        rows = new ArrayList<>();
        try {
            for (CSVRecord record : RowRecords) {
                String[] row = new String[record.size()];
                for (int i = 0; i < record.size(); i++) {
                    row[i] = record.get(i);
                }
                rows.add(row);
            }
            ReportManager.logDiscrete("Read all CSV rows from \"" + csvFilePath + "\".", Level.DEBUG);
        } catch (Exception e) {
            ReportManager.logDiscrete("Could not retrieve rows: " + e.getMessage(), Level.ERROR);
        }
        return rows;
    }

    /**
     * Retrieves the column names from the CSV file.
     *
     * @return a list of column names as strings.
     */
    public List<String> getColumns() {
        try {
            List<String> columns = new ArrayList<>(records.getHeaderNames());
            ReportManager.logDiscrete("Read CSV column names from \"" + csvFilePath + "\".", Level.DEBUG);
            return columns;
        } catch (Exception e) {
            ReportManager.logDiscrete("Could not retrieve columns: " + e.getMessage(), Level.ERROR);
            return Collections.emptyList();
        }
    }

    /**
     * Maps each column name to its corresponding list of row data.
     *
     * @return a map where keys are column names and values are lists of column data.
     */
    public Map<String, List<String>> getColumnsWithData() {
        ColumnWithRows = new HashMap<>();
        try {
            List<String[]> rows = getRows();
            List<String> columns = getColumns();

            for (int i = 0; i < columns.size(); i++) {
                List<String> columnData = new ArrayList<>();
                for (String[] row : rows) {
                    if (i < row.length) {
                        columnData.add(row[i]);
                    }
                }
                ColumnWithRows.put(columns.get(i), columnData);
            }
        } catch (Exception e) {
            ReportManager.logDiscrete("Could not map CSV columns to row data: " + e.getMessage(), Level.ERROR);
        }
        return ColumnWithRows;
    }

    /**
     * Retrieves the name of the last column in the CSV file.
     *
     * @return the name of the last column, or null if an error occurs.
     */
    public String getLastColumn() {
        try {
            List<String> columns = getColumns();
            return columns.getLast();
        } catch (Exception e) {
            ReportManager.logDiscrete("Could not retrieve the last column: " + e.getMessage(), Level.ERROR);
            return null;
        }
    }

    /**
     * Retrieves the name of a specific column based on its index.
     *
     * @param ColumnNum the 1-based index of the column.
     * @return the column name at the specified index, or null if an error occurs.
     */
    public String getSpecificColumnName(int ColumnNum) {
        try {
            return getColumns().get(ColumnNum - 1);
        } catch (Exception e) {
            ReportManager.logDiscrete("Could not retrieve column name at index " + ColumnNum + ": " + e.getMessage(), Level.ERROR);
            return null;
        }
    }

    /**
     * Retrieves all data for a specific column.
     *
     * @param ColumnName the name of the column.
     * @return a list of strings containing the column data, or an empty list if an error occurs.
     */
    public List<String> getSpecificColumnData(String ColumnName) {
        try {
            return getColumnsWithData().get(ColumnName);
        } catch (Exception e) {
            ReportManager.logDiscrete("Could not retrieve data for column: " + ColumnName + ". " + e.getMessage(), Level.ERROR);
            return Collections.emptyList();
        }
    }

    /**
     * Retrieves all data for a specific column.
     *
     * @param ColumnIndex the 1-based index of the column.
     * @return a list of strings containing the column data, or an empty list if an error occurs.
     */
    public List<String> getSpecificColumnData(int ColumnIndex) {
        try {
            return getColumnsWithData().get(getSpecificColumnName(ColumnIndex));
        } catch (Exception e) {
            ReportManager.logDiscrete("Could not retrieve data for column: " + getSpecificColumnName(ColumnIndex) + ". " + e.getMessage(), Level.ERROR);
            return Collections.emptyList();
        }
    }

    /**
     * Retrieves a specific cell's data based on row number and column name.
     *
     * @param RowNum     the 0-based index of the row.
     * @param ColumnName the name of the column.
     * @return the data in the specified cell, or null if an error occurs.
     */
    public String getCellData(int RowNum, String ColumnName) {
        try {
            String[] row = getRows().get(RowNum);
            List<String> columns = getColumns();
            return row[columns.indexOf(ColumnName)];
        } catch (Exception e) {
            ReportManager.logDiscrete("Could not retrieve cell data for Row: " + RowNum + ", Column: " + ColumnName + ". " + e.getMessage(), Level.ERROR);
            return null;
        }
    }

    /**
     * Retrieves a specific cell's data based on row number and column name.
     *
     * @param RowNum      the 0-based index of the row.
     * @param ColumnIndex the 1-based index of the column.
     * @return the data in the specified cell, or null if an error occurs.
     */
    public String getCellData(int RowNum, int ColumnIndex) {
        try {
            String[] row = getRows().get(RowNum);
            List<String> columns = getColumns();
            return row[columns.indexOf(getSpecificColumnName(ColumnIndex))];
        } catch (Exception e) {
            ReportManager.logDiscrete("Could not retrieve cell data for Row: " + RowNum + ", Column: " + getSpecificColumnName(ColumnIndex) + ". " + e.getMessage(), Level.ERROR);
            return null;
        }
    }

    /**
     * Retrieves the name of the first column in the CSV file.
     *
     * @return the name of the first column,or null if an error occurs.
     */
    public String getFirstColumn() {
        try {
            List<String> columns = getColumns();
            ReportManager.logDiscrete("Read first CSV column name from \"" + csvFilePath + "\".", Level.DEBUG);
            return columns.getFirst();
        } catch (Exception e) {
            ReportManager.logDiscrete("Could not retrieve the first column: " + e.getMessage(), Level.ERROR);
            return null;
        }
    }

    /**
     * Retrieves the minimum value from a specific column.
     *
     * @param columnName the name of the column.
     * @return the minimum value in the column, or Double.NaN if an error occurs.
     */
    public double getMinCellValue(String columnName) {
        try {
            List<String> columnData = getColumnsWithData().get(columnName);
            double min = Double.MAX_VALUE;
            for (String value : columnData) {
                double num = Double.parseDouble(value);
                if (num < min) {
                    min = num;
                }
            }
            ReportManager.logDiscrete("Read minimum CSV cell value " + min + " of column : " + columnName + " from [" + csvFilePath + "].", Level.DEBUG);
            return min;
        } catch (Exception e) {
            ReportManager.logDiscrete("Could not calculate min value for column: " + columnName + ". " + e.getMessage(), Level.ERROR);
            return Double.NaN;
        }
    }

    /**
     * Retrieves the minimum value from a specific column.
     *
     * @param columnIndex the index of the column.
     * @return the minimum value in the column, or Double.NaN if an error occurs.
     */
    public double getMinCellValue(int columnIndex) {
        try {
            List<String> columnData = getColumnsWithData().get(getColumns().get(columnIndex));
            double min = Double.MAX_VALUE;
            for (String value : columnData) {
                double num = Double.parseDouble(value);
                if (num < min) {
                    min = num;
                }
            }
            ReportManager.logDiscrete("Read minimum CSV cell value " + min + " of column : " + getColumns().get(columnIndex) + " from [" + csvFilePath + "].", Level.DEBUG);
            return min;
        } catch (Exception e) {
            ReportManager.logDiscrete("Could not calculate min value for column: " + getColumns().get(columnIndex) + ". " + e.getMessage(), Level.ERROR);
            return Double.NaN;
        }
    }

    /**
     * Retrieves the maximum value from a specific column.
     *
     * @param columnName the name of the column.
     * @return the maximum value in the column, or Double.NaN if an error occurs.
     */
    public double getMaxCellValue(String columnName) {
        try {
            List<String> columnData = getColumnsWithData().get(columnName);
            double max = Double.NEGATIVE_INFINITY;
            for (String value : columnData) {
                double num = Double.parseDouble(value);
                if (num > max) {
                    max = num;
                }
            }
            ReportManager.logDiscrete("Read maximum CSV cell value " + max + " of column : " + columnName + " from [" + csvFilePath + "].", Level.DEBUG);
            return max;
        } catch (Exception e) {
            ReportManager.logDiscrete("Could not calculate max value for column: " + columnName + ". " + e.getMessage(), Level.ERROR);
            return Double.NaN;
        }
    }

    /**
     * Retrieves the maximum value from a specific column.
     *
     * @param columnIndex the name of the column.
     * @return the maximum value in the column, or Double.NaN if an error occurs.
     */
    public double getMaxCellValue(int columnIndex) {
        try {
            List<String> columnData = getColumnsWithData().get(getColumns().get(columnIndex));
            double max = Double.NEGATIVE_INFINITY;
            for (String value : columnData) {
                double num = Double.parseDouble(value);
                if (num > max) {
                    max = num;
                }
            }
            ReportManager.logDiscrete("Read maximum CSV cell value " + max + " of column : " + getColumns().get(columnIndex) + " from [" + csvFilePath + "].", Level.DEBUG);
            return max;
        } catch (Exception e) {
            ReportManager.logDiscrete("Could not calculate max value for column: " + getColumns().get(columnIndex) + ". " + e.getMessage(), Level.ERROR);
            return Double.NaN;
        }
    }

    /**
     * Retrieves the total count of cells in a specific column.
     *
     * @param columnName the name of the column.
     * @return the number of cells in the column, or 0 if an error occurs.
     */
    public int getCellCount(String columnName) {
        try {
            ReportManager.logDiscrete("Read CSV cell count for column " + columnName + " from [" + csvFilePath + "].", Level.DEBUG);
            return getColumnsWithData().get(columnName).size();
        } catch (Exception e) {
            ReportManager.logDiscrete("Could not calculate count for column: " + columnName + ". " + e.getMessage(), Level.ERROR);
            return 0;
        }
    }

    /**
     * Retrieves the total count of cells in a specific column.
     *
     * @param columnIndex the name of the column.
     * @return the number of cells in the column, or 0 if an error occurs.
     */
    public int getCellCount(int columnIndex) {
        try {
            ReportManager.logDiscrete("Read CSV cell count for column " + getColumns().get(columnIndex) + " from [" + csvFilePath + "].", Level.DEBUG);
            return getColumnsWithData().get(getColumns().get(columnIndex)).size();
        } catch (Exception e) {
            ReportManager.logDiscrete("Could not calculate count for column: " + getColumns().get(columnIndex) + ". " + e.getMessage(), Level.ERROR);
            return 0;
        }
    }

    private void initializeVariables() {
        reader = null;
        RowReader = null;
        records = null;
        RowRecords = null;
        rows = null;
        ColumnWithRows = null;
        csvFilePath = "";
    }
}
