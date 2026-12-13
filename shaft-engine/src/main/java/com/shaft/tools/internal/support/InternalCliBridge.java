package com.shaft.tools.internal.support;

import java.io.File;
import java.net.URL;
import java.util.Collection;
import java.util.List;
import java.util.Objects;

/**
 * Internal SPI bridge allowing lower-layer packages ({@code properties}, {@code tools},
 * {@code validation}, {@code gui}, {@code api}) to invoke {@code FileActions} and
 * {@code TerminalActions} utilities without importing {@code com.shaft.cli.*}.
 */
public final class InternalCliBridge {
    private static volatile FileOperations fileOperations;
    private static volatile TerminalOperations terminalOperations;

    private InternalCliBridge() {
        throw new IllegalStateException("Utility class");
    }

    /** Internal file-operation bridge backed by {@code com.shaft.cli.FileActions}. */
    public interface FileOperations {
        void copyFile(String sourceFilePath, String destinationFilePath);

        void renameFile(String filePath, String newFileName);

        void copyFolder(String sourceFolderPath, String destinationFolderPath);

        void copyFolderFromJar(String sourceFolderPath, String destinationFolderPath);

        void copyFileFromJar(String sourceFolderPath, String destinationFolderPath, String fileName);

        void createFolder(String folderPath);

        void deleteFile(String targetFilePath);

        void deleteFolder(String folderPath);

        boolean doesFileExist(String targetFile);

        boolean doesFileExist(String fileFolderName, String fileName, int numberOfRetries);

        String getAbsolutePath(String relativePath);

        String getAbsolutePath(String fileFolderName, String fileName);

        Collection<File> getFileList(String targetDirectory);

        String listFilesInDirectory(String targetDirectory, boolean recursive);

        String getFileChecksum(String targetFileFolderPath, String targetFileName);

        String readFile(String pathToTargetFile);

        String readFile(String fileFolderName, String fileName);

        String readFileReporting(String pathToTargetFile);

        byte[] readFileAsByteArray(String pathToTargetImage);

        void writeToFile(String filePath, String text);

        void writeToFile(String filePath, byte[] content);

        void writeToFile(String fileFolderName, String fileName, String text);

        void writeToFile(String fileFolderName, String fileName, byte[] content);

        void writeToFile(String fileFolderName, String fileName, List<String> text);

        boolean zipFiles(String srcFolder, String destZipFile);

        File unpackArchive(URL url, String destinationFolderPath);

        URL downloadFile(String targetFileURL, String destinationFilePath);
    }

    /** Internal terminal-operation bridge backed by {@code com.shaft.cli.TerminalActions}. */
    public interface TerminalOperations {
        String performTerminalCommand(String command);
    }

    /** Registers the {@code FileActions} implementation. */
    public static void registerFileOperations(FileOperations ops) {
        fileOperations = Objects.requireNonNull(ops, "ops");
    }

    /** Registers the {@code TerminalActions} implementation. */
    public static void registerTerminalOperations(TerminalOperations ops) {
        terminalOperations = Objects.requireNonNull(ops, "ops");
    }

    /** Returns the registered file-operations bridge, initializing {@code FileActions} if needed. */
    public static FileOperations files() {
        FileOperations ops = fileOperations;
        if (ops == null) {
            ensureInitialized("com.shaft.cli.FileActions");
            ops = fileOperations;
        }
        return Objects.requireNonNull(ops, "FileOperations bridge is not initialized");
    }

    /** Returns the registered terminal-operations bridge, initializing {@code TerminalActions} if needed. */
    public static TerminalOperations terminal() {
        TerminalOperations ops = terminalOperations;
        if (ops == null) {
            ensureInitialized("com.shaft.cli.TerminalActions");
            ops = terminalOperations;
        }
        return Objects.requireNonNull(ops, "TerminalOperations bridge is not initialized");
    }

    private static void ensureInitialized(String className) {
        try {
            Class.forName(className, true, InternalCliBridge.class.getClassLoader());
        } catch (ClassNotFoundException | LinkageError ignored) {
            // Optional CLI bridge missing from classpath.
        }
    }
}
