package com.shaft.cli;

import com.shaft.tools.io.internal.CheckpointStatus;
import com.google.common.hash.Hashing;
import com.shaft.tools.internal.support.InternalCliBridge;
import com.shaft.tools.internal.support.JavaHelper;
import com.shaft.tools.internal.support.Poller;
import com.shaft.tools.io.PdfFileManager;
import com.shaft.tools.io.ReportManager;
import com.shaft.tools.io.internal.FailureReporter;
import com.shaft.tools.io.internal.ReportManagerHelper;
import org.apache.commons.io.FileUtils;
import org.apache.commons.io.IOUtils;
import org.apache.commons.io.filefilter.TrueFileFilter;
import org.apache.commons.lang3.SystemUtils;
import org.openqa.selenium.Platform;

import javax.annotation.Nullable;
import java.io.*;
import java.net.JarURLConnection;
import java.net.URI;
import java.net.URL;
import java.net.URLConnection;
import java.nio.file.*;
import java.time.Duration;
import java.util.*;
import java.util.jar.JarEntry;
import java.util.jar.JarFile;
import java.util.stream.Collectors;
import java.util.zip.ZipEntry;
import java.util.zip.ZipFile;
import java.util.zip.ZipOutputStream;

/**
 * Utility class for file-system operations such as copying, deleting,
 * compressing, and extracting files and directories.
 *
 * <p>Use {@link #getInstance()} to obtain an instance. Supports reading
 * file content, computing checksums, and managing file paths across
 * different operating systems.
 *
 * <p><b>Usage example:</b>
 * <pre>{@code
 * FileActions.getInstance().copyFile("source.txt", "dest.txt");
 * }</pre>
 *
 * @see com.shaft.driver.SHAFT.CLI
 */
public class FileActions {
    static {
        InternalCliBridge.registerFileOperations(new InternalCliBridge.FileOperations() {
            @Override public void copyFile(String src, String dst) { getInstance(true).copyFile(src, dst); }
            @Override public void renameFile(String path, String newName) { getInstance(true).renameFile(path, newName); }
            @Override public void copyFolder(String src, String dst) { getInstance(true).copyFolder(src, dst); }
            @Override public void copyFolderFromJar(String src, String dst) { getInstance(true).copyFolderFromJar(src, dst); }
            @Override public void copyFileFromJar(String src, String dst, String fileName) { getInstance(true).copyFileFromJar(src, dst, fileName); }
            @Override public void createFolder(String path) { getInstance(true).createFolder(path); }
            @Override public void deleteFile(String path) { getInstance(true).deleteFile(path); }
            @Override public void deleteFolder(String path) { getInstance(true).deleteFolder(path); }
            @Override public boolean doesFileExist(String target) { return getInstance(true).doesFileExist(target); }
            @Override public boolean doesFileExist(String folder, String fileName, int retries) { return getInstance(true).doesFileExist(folder, fileName, retries); }
            @Override public String getAbsolutePath(String rel) { return getInstance(true).getAbsolutePath(rel); }
            @Override public String getAbsolutePath(String folder, String fileName) { return getInstance(true).getAbsolutePath(folder, fileName); }
            @Override public Collection<File> getFileList(String dir) { return getInstance(true).getFileList(dir); }
            @Override public String listFilesInDirectory(String dir, boolean recursive) { return getInstance(true).listFilesInDirectory(dir, recursive ? (TrueFileFilter) TrueFileFilter.TRUE : (TrueFileFilter) null); }
            @Override public String getFileChecksum(String folder, String fileName) { return getInstance(true).getFileChecksum(new TerminalActions(), folder, fileName); }
            @Override public String readFile(String path) { return getInstance(true).readFile(path); }
            @Override public String readFile(String folder, String fileName) { return getInstance(true).readFile(folder, fileName); }
            @Override public String readFileReporting(String path) { return new FileActions().readFile(path); }
            @Override public byte[] readFileAsByteArray(String path) { return getInstance(true).readFileAsByteArray(path); }
            @Override public void writeToFile(String path, String text) { getInstance(true).writeToFile(path, text); }
            @Override public void writeToFile(String path, byte[] content) { getInstance(true).writeToFile(path, content); }
            @Override public void writeToFile(String folder, String fileName, String text) { getInstance(true).writeToFile(folder, fileName, text); }
            @Override public void writeToFile(String folder, String fileName, byte[] content) { getInstance(true).writeToFile(folder, fileName, content); }
            @Override public void writeToFile(String folder, String fileName, List<String> text) { getInstance(true).writeToFile(folder, fileName, text); }
            @Override public boolean zipFiles(String src, String dst) { return getInstance(true).zipFiles(src, dst); }
            @Override public File unpackArchive(URL url, String dst) { return getInstance(true).unpackArchive(url, dst); }
            @Override public URL downloadFile(String url, String dst) { return getInstance(true).downloadFile(url, dst); }
        });
    }

    private static final String ERROR_CANNOT_CREATE_DIRECTORY = "Could not create directory: ";
    private boolean internalInstance = false;

    /**
     * Returns a reporting {@code FileActions} instance whose steps appear in the execution report.
     */
    public static FileActions getInstance() {
        return getInstance(false);
    }

    /**
     * Returns a {@code FileActions} instance; internal instances do not report their steps.
     */
    public static FileActions getInstance(boolean internalInstance) {
        var instance = new FileActions();
        instance.internalInstance = internalInstance;
        return instance;
    }

    /**
     * Copies a file from sourceFilePath to destinationFilePath on the local storage
     *
     * @param sourceFilePath      the full (absolute) path of the source file that
     *                            will be copied
     * @param destinationFilePath the full (absolute) path of the desired location
     *                            and file name for the newly created copied file
     */
    public void copyFile(String sourceFilePath, String destinationFilePath) {
        File sourceFile = new File(sourceFilePath);
        File destinationFile = new File(destinationFilePath);
        copyFile(sourceFile, destinationFile);
        passAction("Source File: \"" + sourceFilePath + "\" | Destination File: \"" + destinationFilePath + "\"");
    }

    /**
     * Renames the file at the given path to the new file name in the same folder.
     */
    public void renameFile(String filePath, String newFileName) {
        try {
            var targetFile = new File(filePath);
            String targetDirectory = targetFile.getParentFile().getAbsolutePath();
            File newFile = new File(targetDirectory + File.separator + newFileName);
            if (!targetFile.getPath().equals(newFile.getPath())) {
                FileUtils.copyFile(targetFile, newFile);
                FileUtils.deleteQuietly(targetFile);
                passAction("Target File Path: \"" + filePath + "\", file was renamed to \"" + newFileName + "\".");
            } else {
                passAction("Target File Path: \"" + filePath + "\", already has the desired name \"" + newFileName + "\".");
            }
        } catch (IOException e) {
            failAction(e);
        }
    }

    /**
     * Copies files from sourceDirectory to destinationDirectory using the provided
     * terminalSession. References: <a href="https://www.computerhope.com/unix/ucp.htm">computer hope/unix/ucp.htm</a>
     * <a href="https://docs.microsoft.com/en-us/windows-server/administration/windows-commands/robocopy">robocopy</a>
     *
     * @param terminalSession      an object that determines the type of
     *                             terminalSession which will be used to execute
     *                             this File Action
     * @param sourceDirectory      full path to the sourceDirectory
     * @param destinationDirectory full path to the destinationDirectory
     * @param fileName             target fileName
     * @return a string value that holds the result of this terminal command
     */
    public String copyFile(TerminalActions terminalSession, String sourceDirectory, String destinationDirectory,
                           String fileName) {
        String command;
        if (isTargetOSUnixBased()) {
            if (fileName.trim().isEmpty()) {
                command = "rsync --verbose --recursive " + sourceDirectory + File.separator + " "
                        + destinationDirectory;
            } else {
                command = "rsync --verbose --recursive " + sourceDirectory + File.separator + fileName + " "
                        + destinationDirectory + File.separator;
            }
        } else {
            command = "robocopy  /e /v /fp " + sourceDirectory + " " + destinationDirectory + " " + fileName;
        }
        String terminalLog = terminalSession.performTerminalCommand(command);
        passAction("Source Directory: \"" + sourceDirectory + "\" | Destination Directory: \"" + destinationDirectory
                + "\" | File Name: \"" + fileName + "\"", terminalLog);
        return terminalLog;
    }

    /**
     * Lists the files directly inside the target directory as a newline-separated string.
     */
    public String listFilesInDirectory(String targetDirectory) {
        String files = listFiles(targetDirectory, true).stream()
                .map(File::getName)
                .collect(Collectors.joining(System.lineSeparator()));
        passAction("Target Directory: \"" + targetDirectory + "\"", files.trim());
        return files.trim();
    }

    /**
     * Lists the files inside the target directory, recursing into subfolders when a recursive
     * filter is given.
     */
    public String listFilesInDirectory(String targetDirectory, TrueFileFilter recursively) {
        String files = listFiles(targetDirectory, TrueFileFilter.TRUE.equals(recursively)).stream()
                .map(File::getName)
                .collect(Collectors.joining(System.lineSeparator()));
        passAction("Target Directory: \"" + targetDirectory + "\"", files.trim());
        return files.trim();
    }

    /**
     * Returns every file inside the target directory and its subfolders.
     */
    public Collection<File> getFileList(String targetDirectory) {
        Collection<File> filesList = listFiles(targetDirectory, true);
        passAction("Target Directory: \"" + targetDirectory + "\" | Files Found: \"" + filesList.size() + "\"");
        return filesList;
    }

    private List<File> listFiles(String targetDirectory, boolean recursive) {
        try {
            Path targetPath = Path.of(targetDirectory);
            if (!Files.exists(targetPath)) {
                return Collections.emptyList();
            }
            if (Files.isRegularFile(targetPath)) {
                return List.of(targetPath.toFile());
            }
            int depth = recursive ? Integer.MAX_VALUE : 1;
            try (var paths = Files.walk(targetPath, depth)) {
                return paths.filter(Files::isRegularFile)
                        .sorted()
                        .map(Path::toFile)
                        .toList();
            }
        } catch (Exception rootCauseException) {
            failAction("Could not list files in directory \"" + targetDirectory + "\".", rootCauseException);
            return Collections.emptyList();
        }
    }

    /**
     * Lists all files inside the targetDirectory
     *
     * @param terminalSession an object that determines the type of terminalSession
     *                        which will be used to execute this File Action
     * @param targetDirectory full path to the targetDirectory
     * @return a string value that holds the result of this terminal command
     */
    public String listFilesInDirectory(TerminalActions terminalSession, String targetDirectory) {
        List<String> commands;
        if (isTargetOSUnixBased()) {
            commands = Collections.singletonList("ls " + targetDirectory);
        } else {
            commands = Collections.singletonList("dir " + targetDirectory);
        }
        String log = terminalSession.performTerminalCommands(commands);
        passAction("TargetDirectory: \"" + targetDirectory + "\"", log);
        return log;
    }

    /**
     * This method is used to compute the SHA256 checksum for any file. This
     * checksum can be used to compare two files and confirm that they are
     * identical, regardless of the file type.
     *
     * @param terminalSession                    provides information about the
     *                                           machine which contains the target
     *                                           file
     * @param targetFileFolderPath               the full absolute path of the
     *                                           folder that contains the target
     *                                           file, must end with a slash "/"
     * @param targetFileName                     the name and extension of the
     *                                           target file
     * @param pathToTempDirectoryOnRemoteMachine [OPTIONAL] to be used in case of
     *                                           dockerized target machine. This is
     *                                           a temporary directory that will be
     *                                           created on the remote machine to
     *                                           extract a file from inside a
     *                                           docker, and will be deleted
     *                                           afterward
     * @return a string that holds the SHA256 checksum for the target file
     */
    public String getFileChecksum(TerminalActions terminalSession, String targetFileFolderPath,
                                  String targetFileName, String... pathToTempDirectoryOnRemoteMachine) {
        String targetFilePath = copyFileToLocalMachine(terminalSession, targetFileFolderPath, targetFileName,
                pathToTempDirectoryOnRemoteMachine);
        // read file
        byte[] fileBytes;
        String sha256 = "";
        try {
            fileBytes = Files.readAllBytes(Paths.get(targetFilePath));
            sha256 = Hashing.sha256().hashBytes(fileBytes).toString();
        } catch (IOException rootCauseException) {
            failAction("Could not read file \"" + targetFilePath + "\".", rootCauseException);
        }
        passAction("Target File: \"" + targetFilePath + "\" | SHA-256: \"" + sha256 + "\"");
        return sha256;
    }

    /**
     * This method is used to copy a certain file from a remote machine (dockerized
     * or not) to the current execution machine.
     *
     * @param terminalSession                    provides information about the
     *                                           machine which contains the target
     *                                           file
     * @param targetFileFolderPath               the full absolute path of the
     *                                           folder that contains the target
     *                                           file, must end with a slash "/"
     * @param targetFileName                     the name and extension of the
     *                                           target file
     * @param pathToTempDirectoryOnRemoteMachine [OPTIONAL] to be used in case of
     *                                           dockerized target machine. This is
     *                                           a temporary directory that will be
     *                                           created on the remote machine to
     *                                           extract a file from inside a
     *                                           docker, and will be deleted
     *                                           afterward
     * @return a string that holds the full absolute path (inside a temporary
     * folder) for the file that was copied to the local machine
     */
    public String copyFileToLocalMachine(TerminalActions terminalSession, String targetFileFolderPath,
                                         String targetFileName, String... pathToTempDirectoryOnRemoteMachine) {
        String targetFilePath = targetFileFolderPath + targetFileName;
        TerminalActions terminalSessionForRemoteMachine = new TerminalActions();
        // fetch file from inside docker to the machine itself
        if (terminalSession.hasDockerTarget()) {
            terminalSessionForRemoteMachine = new TerminalActions(terminalSession.getSshHostName(),
                    terminalSession.getSshPortNumber(), terminalSession.getSshUsername(),
                    terminalSession.getSshKeyFileFolderName(), terminalSession.getSshKeyFileName());
            // copy from docker to machine
            terminalSessionForRemoteMachine.performTerminalCommand("rm -r " + pathToTempDirectoryOnRemoteMachine[0]);
            terminalSessionForRemoteMachine
                    .performTerminalCommand("mkdir -p " + pathToTempDirectoryOnRemoteMachine[0] + targetFileFolderPath);
            terminalSessionForRemoteMachine.performTerminalCommand("docker cp " + terminalSession.getDockerName() + ":"
                    + targetFilePath + " " + pathToTempDirectoryOnRemoteMachine[0] + targetFilePath);
            targetFilePath = pathToTempDirectoryOnRemoteMachine[0] + targetFilePath;
        }
        // fetch file from terminal session to local machine
        if (terminalSession.isRemoteTerminal()) {
            // remote regular
            String sshParameters = "-i " + FileActions.getInstance(true).getAbsolutePath(terminalSession.getSshKeyFileFolderName(),
                    terminalSession.getSshKeyFileName()) + " -P " + terminalSession.getSshPortNumber();

            String pathToRemoteFileThatWillBeCopied = targetFilePath;
            String source = terminalSession.getSshUsername() + "@" + terminalSession.getSshHostName() + ":"
                    + pathToRemoteFileThatWillBeCopied;

            // creating local temp directory
            String pathToLocalParentFolder = FileActions.getInstance(true).getAbsolutePath("target/temp");
            FileActions.getInstance(true).deleteFolder(pathToLocalParentFolder);
            FileActions.getInstance(true).createFolder(pathToLocalParentFolder);

            String destination = Path.of(pathToLocalParentFolder, targetFileName).toString();
            targetFilePath = destination;

            String command = "scp -v -o StrictHostKeyChecking=no " + sshParameters + " -r " + source + " "
                    + destination;

            // restricting file access to bypass jenkins issue
            (new TerminalActions()).performTerminalCommand("chmod 400 " + FileActions
                    .getInstance(true).getAbsolutePath(terminalSession.getSshKeyFileFolderName(), terminalSession.getSshKeyFileName()));

            (new TerminalActions()).performTerminalCommand(command);
        }
        // else local regular
        // it's already on the local machine so no need to do anything here

        // clean temp directory on remote machine
        if (terminalSession.hasDockerTarget() && terminalSession.isRemoteTerminal()) {
            terminalSessionForRemoteMachine.performTerminalCommand("rm -r " + Arrays.toString(pathToTempDirectoryOnRemoteMachine));
        }

        passAction("Target File Path: \"" + targetFilePath + "\"");
        return targetFilePath;
    }

    /**
     * Deletes a file from the local storage
     *
     * @param targetFilePath the full (absolute) path of the source file that will
     *                       be deleted
     */
    public void deleteFile(String targetFilePath) {
        if (isProtectedDeletionTarget(targetFilePath)) {
            if (!internalInstance) {
                passAction("Target File Path: \"" + targetFilePath + "\", file was not deleted.");
            }
            return;
        }
        File targetFile;
        targetFile = new File(targetFilePath);
        boolean wasFileDeleted = FileUtils.deleteQuietly(targetFile);
        if (!wasFileDeleted) {
            targetFile = new File((new File(targetFilePath)).getAbsolutePath());
            wasFileDeleted = FileUtils.deleteQuietly(targetFile);
        }
        String negation = wasFileDeleted ? "" : "not ";
        //if (!wasFileDeleted)
        //ReportManager.log("File was not deleted: `"+targetFilePath+"`", Level.WARN);
        passAction("Target File Path: \"" + targetFilePath + "\", file was " + negation + "deleted.");
    }

    /**
     * Writes the given lines to a file in the given folder, creating it when needed.
     */
    public void writeToFile(String fileFolderName, String fileName, List<String> text) {
        byte[] textToBytes = String.join(System.lineSeparator(), text).getBytes();
        writeToFile(fileFolderName, fileName, textToBytes);
    }

    /**
     * Writes the given bytes to the file at the given path, creating it when needed.
     */
    public void writeToFile(String filePath, byte[] content) {
        String absoluteFilePath = (new File(filePath)).getAbsolutePath();
        try {
            Path targetFilePath = Paths.get(absoluteFilePath);
            FileUtils.writeByteArrayToFile(targetFilePath.toFile(), content);
            passAction("Target File Path: \"" + targetFilePath + "\" | Bytes Written: \"" + content.length + "\"");
        } catch (InvalidPathException | IOException rootCauseException) {
            failAction("Folder Name: \"" + filePath + "\".", rootCauseException);
        }
    }

    /**
     * Writes the given text to the file at the given path, creating it when needed.
     */
    public void writeToFile(String filePath, String text) {
        byte[] textToBytes = text.getBytes();
        writeToFile(filePath, textToBytes);
    }

    /**
     * Writes the given bytes to a file in the given folder, creating it when needed.
     */
    public void writeToFile(String fileFolderName, String fileName, byte[] content) {
        writeToFile(joinFolderAndFile(fileFolderName, fileName), content);
    }

    /**
     * Writes the given text to a file in the given folder, creating it when needed.
     */
    public void writeToFile(String fileFolderName, String fileName, String text) {
        byte[] textToBytes = text.getBytes();
        writeToFile(fileFolderName, fileName, textToBytes);
    }

    /**
     * Reads the text content of a PDF file in the given folder.
     */
    @SuppressWarnings("unused")
    public String readPDF(String fileFolderName, String fileName) {
        return new PdfFileManager(joinFolderAndFile(fileFolderName, fileName)).readFileContent();
    }

    /**
     * Reads the text content of the PDF file at the given relative path.
     */
    public String readPDF(String relativeFilePath) {
        return new PdfFileManager(relativeFilePath).readFileContent();
    }

    /**
     * Reads a text file in the given folder.
     */
    public String readFile(String fileFolderName, String fileName) {
        return readFile(joinFolderAndFile(fileFolderName, fileName));
    }

    /**
     * Joins a folder and file name with exactly one separator. Folder-path properties are
     * commonly overridden without a trailing slash (for example {@code allureResultsFolderPath=
     * allure-results}), and raw concatenation then writes files like
     * {@code allure-resultsenvironment.xml} into the project root.
     */
    private static String joinFolderAndFile(String fileFolderName, String fileName) {
        if (fileFolderName == null || fileFolderName.isEmpty()) {
            return fileName;
        }
        if (fileFolderName.endsWith("/") || fileFolderName.endsWith("\\")) {
            return fileFolderName + fileName;
        }
        return fileFolderName + "/" + fileName;
    }

    /**
     * Reads the file at the given path as a byte array.
     */
    public byte[] readFileAsByteArray(String pathToTargetImage) {
        byte[] data = new byte[0];
        String absoluteFilePath = getAbsolutePath(pathToTargetImage);
        Path filePath = Paths.get(absoluteFilePath);

        try {
            data = Files.readAllBytes(filePath);
            passAction("File Path: \"" + filePath + "\"");
        } catch (IOException rootCauseException) {
            failAction(rootCauseException);
        }
        return data;
    }

    /**
     * Reads the text file at the given path.
     */
    public String readFile(String pathToTargetFile) {
        String absoluteFilePath = getAbsolutePath(pathToTargetFile);
        String text = "";
        try {
            text = Files.readString(new File(absoluteFilePath).toPath());
            passAction("File Path: \"" + absoluteFilePath + "\"", text);
        } catch (IOException rootCauseException) {
            failAction(rootCauseException);
        }
        return text;
    }

    /**
     * Tests whether the file or directory denoted by this abstract pathname exists.
     *
     * @param fileFolderName  The location of the folder that contains the target
     *                        file, relative to the project's root folder, ending
     *                        with a /
     * @param fileName        The name of the target file (including its extension
     *                        if any)
     * @param numberOfRetries number of times to try to find the file, given that
     *                        each retry is separated by a 500 millisecond wait time
     * @return true if the file exists, false if it doesn't
     */
    public boolean doesFileExist(String fileFolderName, String fileName, int numberOfRetries) {
        if (numberOfRetries <= 0) {
            passAction("File Path: \"" + fileFolderName + fileName + "\"");
            return false;
        }
        File target = new File(fileFolderName + fileName).getAbsoluteFile();
        Duration pollInterval = Duration.ofMillis(500);
        Duration timeout = pollInterval.multipliedBy(Math.max(0, numberOfRetries - 1));
        boolean doesFileExit = Poller.await(timeout, pollInterval, 1.0, pollInterval, () -> {
            try {
                return target.exists();
            } catch (Exception rootCauseException) {
                ReportManagerHelper.logDiscrete(rootCauseException);
                return false;
            }
        });
        passAction("File Path: \"" + fileFolderName + fileName + "\"");
        return doesFileExit;
    }

    /**
     * Returns whether a file or folder exists at the given path.
     */
    public boolean doesFileExist(String targetFile) {
        boolean doesFileExit = false;
        try {
            doesFileExit = (new File(targetFile)).getAbsoluteFile().exists();
        } catch (Exception rootCauseException) {
            failAction(rootCauseException);
        }
        passAction("File Path: \"" + targetFile + "\"");
        return doesFileExit;
    }

    /**
     * Returns the full (absolute) file/folder path using the project-relative
     * fileFolderName and the fileName
     *
     * @param fileFolderName The location of the folder that contains the target
     *                       file, relative to the project's root directory, ending
     *                       with a /
     * @param fileName       The name of the target file (including its extension if
     *                       any)
     * @return a string value that represents the full/absolute file/folder path
     */
    public String getAbsolutePath(String fileFolderName, String fileName) {
        String filePath = "";
        try {
            filePath = (new File(fileFolderName + fileName)).getAbsolutePath();
            passAction("Relative File Path: \"" + fileFolderName + fileName + "\"", filePath);
        } catch (Exception rootCauseException) {
            failAction(rootCauseException);
        }
        return filePath;
    }

    /**
     * Returns the full (absolute) file/folder path using the project-relative relativePath
     *
     * @param relativePath The location of the target file or folder, relative to the project's root directory, ending with a / if it's a folder
     * @return a string value that represents the full/absolute file/folder path
     */
    public String getAbsolutePath(String relativePath) {
        relativePath = JavaHelper.appendTestDataToRelativePath(relativePath);

        String filePath = "";
        try {
            filePath = (new File(relativePath)).getAbsolutePath();
            passAction("Relative Folder Path: \"" + relativePath + "\"", filePath);
        } catch (Exception rootCauseException) {
            failAction(rootCauseException);
        }
        return filePath;
    }

    /**
     * Copies a folder and its contents to the destination folder.
     */
    public void copyFolder(String sourceFolderPath, String destinationFolderPath) {
        File sourceFolder = new File(sourceFolderPath);
        File destinationFolder = new File(destinationFolderPath);
        try {
            FileUtils.copyDirectory(sourceFolder, destinationFolder);
            passAction(
                    "Source Folder: \"" + sourceFolderPath + "\" | Destination Folder: \"" + destinationFolder + "\"");
        } catch (IOException rootCauseException) {
            failAction(rootCauseException);
        }
    }

    /**
     * Copies a folder from inside the running JAR to the destination folder.
     */
    public void copyFolderFromJar(String sourceFolderPath, String destinationFolderPath) {
        try {
            URL url = createJarResourceUrl(sourceFolderPath);
            JarURLConnection jarConnection = (JarURLConnection) url.openConnection();
            JarFile jarFile = jarConnection.getJarFile();

            /*
             * Iterate all entries in the jar file.
             */
            for (Enumeration<JarEntry> e = jarFile.entries(); e.hasMoreElements(); ) {

                JarEntry jarEntry = e.nextElement();
                String jarEntryName = jarEntry.getName();
                String jarConnectionEntryName = jarConnection.getEntryName();

                /*
                 * Extract files only if they match the path.
                 */
                if (jarEntryName.startsWith(jarConnectionEntryName)) {

                    String filename = jarEntryName.startsWith(jarConnectionEntryName) ? jarEntryName.substring(jarConnectionEntryName.length()) : jarEntryName;
                    File currentFile = new File(destinationFolderPath, filename);
                    if (!currentFile.toPath().normalize().startsWith(new File(destinationFolderPath).toPath())) {
                        throw new Exception("Bad zip entry");
                    }
                    if (jarEntry.isDirectory()) {
                        boolean success = currentFile.mkdirs();
                        if (success) {
                            ReportManager.logDiscrete("Created directory: " + currentFile + ".");
                        }
                    } else {
                        InputStream is = jarFile.getInputStream(jarEntry);
                        OutputStream out = FileUtils.openOutputStream(currentFile);
                        IOUtils.copy(is, out);
                        is.close();
                        out.close();
                    }
                }
            }
        } catch (Exception rootCauseException) {
            failAction(rootCauseException);
        }
    }

    /**
     * Copies a single file from a folder inside the running JAR to the destination folder.
     */
    public void copyFileFromJar(String sourceFolderPath, String destinationFolderPath, String fileName) {
        try {
            URL url = createJarResourceUrl(sourceFolderPath);
            JarURLConnection jarConnection = (JarURLConnection) url.openConnection();
            JarFile jarFile = jarConnection.getJarFile();

            /*
             * Iterate all entries in the jar file.
             */
            for (Enumeration<JarEntry> e = jarFile.entries(); e.hasMoreElements(); ) {

                JarEntry jarEntry = e.nextElement();
                String jarEntryName = jarEntry.getName();
                String jarConnectionEntryName = jarConnection.getEntryName();

                /*
                 * Extract files only if they match the path.
                 */
                if (jarEntryName.startsWith(jarConnectionEntryName) && jarEntryName.contains(fileName)) {

                    String filename = jarEntryName.startsWith(jarConnectionEntryName) ? jarEntryName.substring(jarConnectionEntryName.length()) : jarEntryName;
                    File currentFile = new File(destinationFolderPath, filename);
                    if (!currentFile.toPath().normalize().startsWith(new File(destinationFolderPath).toPath())) {
                        throw new Exception("Bad zip entry");
                    }
                    if (jarEntry.isDirectory()) {
                        boolean success = currentFile.mkdirs();
                        if (success) {
                            ReportManager.logDiscrete("Created directory: " + currentFile + ".");
                        }
                    } else {
                        InputStream is = jarFile.getInputStream(jarEntry);
                        OutputStream out = FileUtils.openOutputStream(currentFile);
                        IOUtils.copy(is, out);
                        is.close();
                        out.close();
                    }
                }
            }
        } catch (Exception rootCauseException) {
            failAction(rootCauseException);
        }
    }

    private URL createJarResourceUrl(String sourceFolderPath) throws Exception {
        String sourcePath = sourceFolderPath.startsWith("jar:") ? sourceFolderPath.substring("jar:".length()) : sourceFolderPath;
        int jarEntrySeparatorIndex = sourcePath.indexOf("!/");
        if (jarEntrySeparatorIndex < 0) {
            throw new IllegalArgumentException("Jar resource path must contain '!/': " + sourceFolderPath);
        }

        String jarFilePath = sourcePath.substring(0, jarEntrySeparatorIndex);
        String jarEntryPath = sourcePath.substring(jarEntrySeparatorIndex);
        URL jarFileUrl;
        if (jarFilePath.startsWith("file:")) {
            try {
                jarFileUrl = URI.create(jarFilePath).toURL();
            } catch (IllegalArgumentException e) {
                jarFileUrl = new File(jarFilePath.substring("file:".length())).toURI().toURL();
            }
        } else {
            jarFileUrl = new File(jarFilePath).toURI().toURL();
        }
        return URI.create("jar:" + jarFileUrl.toURI() + jarEntryPath).toURL();
    }

    /**
     * Deletes the folder at the given path together with its contents.
     */
    public void deleteFolder(String folderPath) {
        deleteFile(folderPath);
    }

    private static boolean isProtectedDeletionTarget(String targetFilePath) {
        if (targetFilePath == null || targetFilePath.isBlank()) {
            return true;
        }
        String trimmedPath = targetFilePath.trim();
        if (".".equals(trimmedPath) || "..".equals(trimmedPath)) {
            return true;
        }
        try {
            Path normalizedTarget = Path.of(trimmedPath).toAbsolutePath().normalize();
            Path userDirectory = Path.of(System.getProperty("user.dir")).toAbsolutePath().normalize();
            return normalizedTarget.equals(userDirectory) || userDirectory.startsWith(normalizedTarget);
        } catch (Exception ignored) {
            return true;
        }
    }

    /**
     * Creates the folder at the given path, including missing parents.
     */
    public void createFolder(String folderPath) {
        try {
            FileUtils.forceMkdir(new File(folderPath));
            passAction("Target Folder: \"" + folderPath + "\"");
        } catch (IOException rootCauseException) {
            failAction(rootCauseException);
        }
    }

    /**
     * Creates an empty file in the given folder.
     */
    public void createFile(String folderPath, String fileName) {
        try {
            FileUtils.forceMkdir(new File(folderPath));
            FileUtils.touch(new File(folderPath + fileName));
            passAction("Target Folder: \"" + folderPath + "\", Target File: \"" + fileName + "\"");
        } catch (java.nio.file.FileAlreadyExistsException fileAlreadyExistsException) {
            passAction("Target Folder: \"" + folderPath + "\", Target File: \"" + fileName + "\" already exists.");
        } catch (IOException rootCauseException) {
            failAction("Target Folder: \"" + folderPath + "\", Target File: \"" + fileName + "\"", rootCauseException);
        }
    }

    /**
     * Zips the source folder into the destination archive and returns whether it succeeded.
     */
    @SuppressWarnings("UnusedReturnValue")
    public boolean zipFiles(String srcFolder, String destZipFile) {
        boolean result = false;
        try (var fileWalker = Files.walk(Paths.get(srcFolder))) {
            if (com.shaft.properties.internal.Properties.reporting.debugMode()) {
                var log = new StringBuilder();
                fileWalker.filter(Files::isRegularFile)
                        .forEach(filePath -> {
                            log.append(filePath);
                            log.append("\n");
                        });
                ReportManager.log("Archiving the following files:\n" + log);
            }
            zipFolder(srcFolder, destZipFile);
            result = true;
            passAction("Target Folder: \"" + srcFolder + "\" | Destination Archive: \"" + destZipFile + "\"");
        } catch (Exception rootCauseException) {
            failAction(rootCauseException);
        }
        return result;
    }

    /**
     * Downloads the archive at the URL and unpacks it into the destination folder.
     *
     * @return the downloaded archive file inside the destination folder
     */
    @SuppressWarnings("UnusedReturnValue")
    public File unpackArchive(URL url, String destinationFolderPath) {
        File targetDir = new File(destinationFolderPath).toPath().toAbsolutePath().normalize().toFile();
        if (!targetDir.exists() && !targetDir.mkdirs()) {
            failAction("file: " + url.toString() + " to directory: " + destinationFolderPath);
        }
        File unpacked = null;
        try (InputStream raw = openArchiveConnection(url).getInputStream();
             InputStream in = new BufferedInputStream(raw, 1024)) {
            String urlText = url.toString();
            int dot = urlText.lastIndexOf('.');
            String suffix = (dot >= 0 && urlText.length() - dot <= 5 && !urlText.substring(dot).contains("/"))
                    ? urlText.substring(dot)
                    : ".zip";
            File zip = File.createTempFile("archive_", suffix, targetDir);
            zip.deleteOnExit();
            try (OutputStream out = new BufferedOutputStream(new FileOutputStream(zip))) {
                copyInputStream(in, out);
            }
            unpacked = unpackArchive(zip, targetDir);
            passAction("Target URL\"" + url + "\" | Destination Folder: \"" + destinationFolderPath + "\"");
        } catch (IOException rootCauseException) {

            failAction("file: " + url + " to directory: " + destinationFolderPath, rootCauseException);
        }
        return unpacked;
    }

    private static URLConnection openArchiveConnection(URL url) throws IOException {
        URLConnection connection = url.openConnection();
        connection.setConnectTimeout(30_000);
        connection.setReadTimeout(60_000);
        return connection;
    }

    /**
     * Downloads the file at the URL to the destination path with default timeouts.
     *
     * @return the URL of the downloaded file
     */
    public @Nullable URL downloadFile(String targetFileURL, String destinationFilePath) {
        return downloadFile(targetFileURL, destinationFilePath, 0, 0);
    }

    /**
     * Downloads the file at the URL to the destination path with the given connection and read
     * timeouts in milliseconds.
     *
     * @return the URL of the downloaded file
     */
    public @Nullable URL downloadFile(String targetFileURL, String destinationFilePath, int connectionTimeout,
                            int readTimeout) {
        if (targetFileURL != null && destinationFilePath != null) {
            // force discrete logging
            boolean initialLoggingState = ReportManagerHelper.getDiscreteLogging();
            ReportManagerHelper.setDiscreteLogging(false);
            try {
                ReportManager.logDiscrete("Downloading file from \"" + targetFileURL + "\" to \""
                        + destinationFilePath + "\".");
                FileUtils.copyURLToFile(URI.create(targetFileURL).toURL(), new File(destinationFilePath), connectionTimeout,
                        readTimeout);
                ReportManager.logDiscrete("File download completed.");
                URL downloadedFile = new File(destinationFilePath).toURI().toURL();
                passAction("Target File URL\"" + targetFileURL + "\" | Destination Folder: \"" + destinationFilePath
                        + "\" | Connection Timeout: \"" + connectionTimeout + "\" | Read Timeout: \"" + readTimeout
                        + "\"");

                return downloadedFile;
            } catch (IOException rootCauseException) {

                failAction("Target File URL: \"" + targetFileURL + "\", and Destination File Path: \""
                        + destinationFilePath + "\"", rootCauseException);
                return null;
            } finally {
                ReportManagerHelper.setDiscreteLogging(initialLoggingState);
            }
        } else {
            failAction("Target File URL: \"" + targetFileURL + "\", and Destination File Path: \"" + destinationFilePath
                    + "\"");
            return null;
        }
    }

    private void passAction(String testData) {
        if (!internalInstance) {
            String actionName = Thread.currentThread().getStackTrace()[2].getMethodName();
            reportActionResult(actionName, testData, null, true);
        }
    }

    private void passAction(String testData, String log) {
        if (!internalInstance) {
            String actionName = Thread.currentThread().getStackTrace()[2].getMethodName();
            reportActionResult(actionName, testData, log, true);
        }
    }

    private void failAction(String testData, Exception... rootCauseException) {
        String actionName = Thread.currentThread().getStackTrace()[2].getMethodName();
        failAction(actionName, testData, rootCauseException);

    }

    private void failAction(Exception... rootCauseException) {
        String actionName = Thread.currentThread().getStackTrace()[2].getMethodName();
        failAction(actionName, null, rootCauseException);
    }

    private void failAction(String actionName, @Nullable String testData, Exception... rootCauseException) {
        Exception cause = getRootCauseException(testData, rootCauseException);
        String message = reportActionResult(actionName, testData, null, false, cause);
        FailureReporter.fail(FileActions.class, message, cause);
    }

    private Exception getRootCauseException(@Nullable String testData, Exception... rootCauseException) {
        if (rootCauseException != null && rootCauseException.length > 0 && rootCauseException[0] != null) {
            return rootCauseException[0];
        }
        return new IllegalStateException(testData == null || testData.isBlank() ? "File action failed." : testData);
    }

    private String reportActionResult(String actionName, @Nullable String testData, @Nullable String log, Boolean passFailStatus, Exception... rootCauseException) {
        String normalizedAction = actionName.substring(0, 1).toUpperCase() + actionName.substring(1);
        String message = buildActionMessage(normalizedAction, testData, passFailStatus);
        List<List<Object>> attachments = collectActionAttachments(normalizedAction, testData, log, rootCauseException);
        logFileActionResult(message, attachments, passFailStatus);
        return message;
    }

    private static String buildActionMessage(String actionName, @Nullable String testData, Boolean passFailStatus) {
        String verdict = Boolean.TRUE.equals(passFailStatus) ? "completed." : "failed.";
        String base = "File action \"" + actionName + "\" " + verdict;
        if (testData != null && testData.length() < 500 && !testData.isEmpty()) {
            return base + " Input: \"" + testData + "\".";
        }
        return base;
    }

    private static List<List<Object>> collectActionAttachments(
            String actionName, @Nullable String testData, @Nullable String log, Exception... rootCauseException) {
        List<List<Object>> attachments = new ArrayList<>();
        if (testData != null && testData.length() >= 500) {
            attachments.add(Arrays.asList("File Action Test Data - " + actionName, "Actual Value", testData));
        }
        if (log != null && !log.trim().isEmpty()) {
            attachments.add(Arrays.asList("File Action Actual Result", "Command Log", log));
        }
        if (rootCauseException != null && rootCauseException.length >= 1) {
            attachments.add(Arrays.asList("File Action Exception - " + actionName,
                    "Stacktrace", ReportManagerHelper.formatStackTraceToLogEntry(rootCauseException[0])));
        }
        return attachments;
    }

    private static void logFileActionResult(String message, List<List<Object>> attachments, Boolean passFailStatus) {
        // Minimize File Action log steps and move them to discrete logs if called within shaft-engine itself.
        StackTraceElement[] stackTrace = Thread.currentThread().getStackTrace();
        StackTraceElement parentMethod = stackTrace[4];
        if (parentMethod.getClassName().contains("shaft")) {
            ReportManager.logDiscrete(message);
            return;
        }
        CheckpointStatus status = Boolean.TRUE.equals(passFailStatus) ? CheckpointStatus.PASS : CheckpointStatus.FAIL;
        List<List<Object>> payload = attachments.isEmpty() ? List.of() : attachments;
        ReportManagerHelper.log(message, payload, status);
    }

    private boolean isTargetOSUnixBased() {
        if (com.shaft.properties.internal.Properties.platform.executionAddress().equals("local")) {
            // local execution
            if (SystemUtils.IS_OS_WINDOWS) {
                return false;
            } else if (SystemUtils.IS_OS_LINUX || SystemUtils.IS_OS_MAC) {
                return true;
            } else {
                ReportManager.logDiscrete("Unsupported OS type. Falling back to Unix-style commands.");
                return true;
            }
        } else {
            // remote execution
            String targetOS = com.shaft.properties.internal.Properties.platform.targetPlatform();
            if (Platform.WINDOWS.name().equals(targetOS)) {
                return false;
            } else if (Platform.LINUX.name().equals(targetOS) || Platform.MAC.name().equals(targetOS)) {
                return true;
            } else {
                ReportManager.logDiscrete("Unsupported OS type, will assume it's unix based.");
                return true;
            }
        }
    }

    private void copyFile(File sourceFile, File destinationFile) {
        try {
            FileUtils.copyFile(sourceFile, destinationFile);
        } catch (IOException rootCauseException) {
            failAction(rootCauseException);
        }
    }

    private void zipFolder(String srcFolder, String destZipFile) {
        /*
         * create the output stream to zip file result
         */
        try (FileOutputStream fileWriter = new FileOutputStream(destZipFile);
             ZipOutputStream zip = new ZipOutputStream(fileWriter)) {

            /*
             * add the folder to the zip
             */
            addFolderToZip("", srcFolder, zip);
            /*
             * close the zip objects
             */
            zip.flush();
        } catch (IOException rootCauseException) {
            failAction(rootCauseException);
        }
    }

    private void addFileToZip(String path, String srcFile, ZipOutputStream zip, boolean flag)
            throws IOException {
        /*
         * create the file object for inputs
         */
        File folder = new File(srcFile);

        /*
         * if the folder is empty add empty folder to the Zip file
         */
        if (flag) {
            zip.putNextEntry(new ZipEntry(path + FileSystems.getDefault().getSeparator() + folder.getName()
                    + FileSystems.getDefault().getSeparator()));
        } else { /*
         * if the current name is directory, recursively traverse it to get the files
         */
            if (folder.isDirectory()) {
                /*
                 * if folder is not empty
                 */
                addFolderToZip(path, srcFile, zip);
            } else {
                /*
                 * write the file to the output
                 */
                try (FileInputStream in = new FileInputStream(srcFile)) {
                    byte[] buf = new byte[1024];
                    int len;
                    zip.putNextEntry(new ZipEntry(path + FileSystems.getDefault().getSeparator() + folder.getName()));
                    while ((len = in.read(buf)) > 0) {
                        /*
                         * Write the Result
                         */
                        zip.write(buf, 0, len);
                    }
                } catch (Exception rootCauseException) {
                    failAction(rootCauseException);
                }
            }
        }
    }

    private void addFolderToZip(String path, String srcFolder, ZipOutputStream zip) throws IOException {
        File folder = new File(srcFolder);

        /*
         * check the empty folder
         */
        if (Objects.requireNonNull(folder.list()).length == 0) {
            addFileToZip(path, srcFolder, zip, true);
        } else {
            /*
             * list the files in the folder
             */
            for (String fileName : Objects.requireNonNull(folder.list())) {
                if (path.isEmpty()) {
                    addFileToZip(folder.getName(), srcFolder + FileSystems.getDefault().getSeparator() + fileName, zip,
                            false);
                } else {
                    addFileToZip(path + FileSystems.getDefault().getSeparator() + folder.getName(),
                            srcFolder + FileSystems.getDefault().getSeparator() + fileName, zip, false);
                }
            }
        }
    }

    private File unpackArchive(File theFile, File targetDir) throws IOException {
        if (!theFile.exists()) {
            throw new IOException(theFile.getAbsolutePath() + " does not exist");
        }
        if (buildDirectory(targetDir)) {
            throw new IOException(ERROR_CANNOT_CREATE_DIRECTORY + targetDir);
        }

        Path normalizedTarget = targetDir.toPath().toAbsolutePath().normalize();
        try (ZipFile zipFile = new ZipFile(theFile)) {
            for (Enumeration<? extends ZipEntry> entries = zipFile.entries(); entries.hasMoreElements(); ) {
                ZipEntry entry = entries.nextElement();
                Path entryPath = normalizedTarget.resolve(entry.getName()).normalize();
                if (!entryPath.startsWith(normalizedTarget))
                    throw new IOException("Bad zip entry");
                File file = entryPath.toFile();
                if (buildDirectory(file.getParentFile())) {
                    throw new IOException(ERROR_CANNOT_CREATE_DIRECTORY + file.getParentFile());
                }
                if (!entry.isDirectory()) {
                    try (InputStream entryStream = zipFile.getInputStream(entry);
                         OutputStream out = new BufferedOutputStream(new FileOutputStream(file))) {
                        copyInputStream(entryStream, out);
                    }
                } else {
                    if (buildDirectory(file)) {
                        throw new IOException(ERROR_CANNOT_CREATE_DIRECTORY + file);
                    }
                }
            }
        } catch (IOException e) {
            throw new IOException(e);
        }
        passAction("Target File\"" + theFile.getAbsolutePath() + "\" | Destination Folder: \"" + targetDir + "\"");
        return theFile;
    }

    private void copyInputStream(InputStream in, OutputStream out) throws IOException {
        try (in; out) {
            in.transferTo(out);
        }
    }

    private boolean buildDirectory(File file) {
        return !file.exists() && !file.mkdirs();
    }
}
