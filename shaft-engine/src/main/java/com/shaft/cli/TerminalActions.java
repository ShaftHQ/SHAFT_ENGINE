package com.shaft.cli;

import com.shaft.tools.io.internal.CheckpointStatus;
import com.jcraft.jsch.*;
import com.shaft.tools.internal.support.InternalCliBridge;
import com.shaft.tools.internal.support.Poller;
import com.shaft.tools.io.ReportManager;
import com.shaft.tools.io.internal.FailureReporter;
import com.shaft.tools.io.internal.ReportManagerHelper;
import lombok.Getter;
import org.apache.commons.lang3.SystemUtils;

import java.io.BufferedReader;
import java.io.File;
import java.io.IOException;
import java.io.InputStream;
import java.io.InputStreamReader;
import java.net.URI;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Duration;
import java.util.*;
import java.util.concurrent.*;
import java.util.function.BooleanSupplier;
import java.util.function.IntSupplier;
import java.util.regex.Pattern;

/**
 * Executes shell commands on local or remote terminals.
 *
 * <p>Supports local OS command execution via {@link ProcessBuilder} and
 * remote command execution over SSH using JSch. Commands can be run
 * synchronously or asynchronously with configurable timeouts.
 *
 * <p><b>Usage example:</b>
 * <pre>{@code
 * SHAFT.CLI.terminal().performTerminalCommand("ls -la");
 * }</pre>
 *
 * @see com.shaft.driver.SHAFT.CLI
 */
@SuppressWarnings("unused")
public class TerminalActions implements AutoCloseable {
    static {
        InternalCliBridge.registerTerminalOperations(command -> getInstance(false, false, true).performTerminalCommand(command));
    }

    @Getter
    private String sshHostName = "";
    @Getter
    private String sshUsername;
    @Getter
    private String sshKeyFileFolderName;
    @Getter
    private String sshKeyFileName;
    @Getter
    private int sshPortNumber = 22;

    @Getter
    private String dockerName = "";
    @Getter
    private String dockerUsername;

    private boolean asynchronous = false;
    private boolean verbose = false;
    private boolean isInternal = false;
    private boolean reuseRemoteSession = false;
    private SshConnectionOptions sshConnectionOptions;
    private Session reusableRemoteSession;
    private ScheduledExecutorService reusableSessionTimeoutScheduler;
    private ScheduledFuture<?> reusableSessionTimeoutTask;
    private final List<Integer> activeLocalPortForwards = new ArrayList<>();
    private final List<Integer> activeRemotePortForwards = new ArrayList<>();
    private final List<SshShellSession> activeShellSessions = new ArrayList<>();

    private static final Pattern TERMINAL_LOG_SECRET_PATTERN = Pattern.compile(
            "(?i)(?<![A-Za-z0-9_])(password|passwd|token|secret|api[-_]?key|access[-_]?token|authorization)\\s*[=:]\\s*(?!\\*\\*\\*)\\S+");
    private static final Pattern TERMINAL_LOG_BEARER_PATTERN = Pattern.compile(
            "(?i)authorization\\s*:\\s*bearer\\s+\\S+");
    private static final Pattern TERMINAL_LOG_URI_CREDENTIALS_PATTERN = Pattern.compile(
            "(?i)(https?://)([^@/\\s]+)@");

    /**
     * This constructor is used for local terminal actions.
     */
    public TerminalActions() {
    }

    /**
     * This constructor is used for local terminal actions.
     *
     * @param asynchronous true for asynchronous execution of commands in a separate thread
     */
    public TerminalActions(boolean asynchronous) {
        this.asynchronous = asynchronous;
    }

    private TerminalActions(boolean asynchronous, boolean verbose, boolean isInternal) {
        this.asynchronous = asynchronous;
        this.verbose = verbose;
        this.isInternal = isInternal;
    }

    /**
     * This constructor is used for local terminal actions inside a docker.
     *
     * @param dockerName     the name of the docker instance that you want to
     *                       execute the terminal command inside
     * @param dockerUsername the username which will be used to access the docker
     *                       instance. Must have the access/privilege to execute the
     *                       terminal command
     * @deprecated Docker-wrapped terminal execution is deprecated for removal; use
     * {@link #performTerminalCommand(String)} on the host or target environment directly.
     */
    @Deprecated(since = "10.2.20260614", forRemoval = true)
    public TerminalActions(String dockerName, String dockerUsername) {
        this.dockerName = dockerName;
        this.dockerUsername = dockerUsername;
    }

    /**
     * This constructor is used for remote terminal actions.
     *
     * @param sshHostName          the IP address or host name for the remote
     *                             machine you want to execute the terminal command
     *                             on.
     * @param sshPortNumber        the port that's used for the SSH service on the
     *                             target machine. Default is 22.
     * @param sshUsername          the username which will be used to access the
     *                             target machine via ssh. Must have the
     *                             access/privilege to execute the terminal command
     * @param sshKeyFileFolderName the directory that holds the ssh key file
     *                             (usually it's somewhere in the test data of the
     *                             current project)
     * @param sshKeyFileName       the name of the ssh key file
     */
    public TerminalActions(String sshHostName, int sshPortNumber, String sshUsername, String sshKeyFileFolderName,
                           String sshKeyFileName) {
        this.sshHostName = sshHostName;
        this.sshPortNumber = sshPortNumber;
        this.sshUsername = sshUsername;
        this.sshKeyFileFolderName = sshKeyFileFolderName;
        this.sshKeyFileName = sshKeyFileName;
    }

    /**
     * This constructor is used for remote terminal actions inside a docker.
     *
     * @param sshHostName          the IP address or host name for the remote
     *                             machine you want to execute the terminal command
     *                             on.
     * @param sshPortNumber        the port that's used for the SSH service on the
     *                             target machine. Default is 22.
     * @param sshUsername          the username which will be used to access the
     *                             target machine via ssh. Must have the
     *                             access/privilege to execute the terminal command
     * @param sshKeyFileFolderName the directory that holds the ssh key file
     *                             (usually it's somewhere in the test data of the
     *                             current project)
     * @param sshKeyFileName       the name of the ssh key file
     * @param dockerName           the name of the docker instance that you want to
     *                             execute the terminal command inside
     * @param dockerUsername       the username which will be used to access the
     *                             docker instance. Must have the access/privilege
     *                             to execute the terminal command
     * @deprecated Docker-wrapped terminal execution is deprecated for removal; use remote or
     * local {@link #performTerminalCommand(String)} without docker wrapping instead.
     */
    @Deprecated(since = "10.2.20260614", forRemoval = true)
    public TerminalActions(String sshHostName, int sshPortNumber, String sshUsername, String sshKeyFileFolderName,
                           String sshKeyFileName, String dockerName, String dockerUsername) {
        this.sshHostName = sshHostName;
        this.sshPortNumber = sshPortNumber;
        this.sshUsername = sshUsername;
        this.sshKeyFileFolderName = sshKeyFileFolderName;
        this.sshKeyFileName = sshKeyFileName;
        this.dockerName = dockerName;
        this.dockerUsername = dockerUsername;
    }

    /**
     * Returns a local, synchronous, reporting terminal.
     */
    public static TerminalActions getInstance() {
        return new TerminalActions();
    }

    /**
     * Returns a local reporting terminal that runs commands asynchronously when requested.
     */
    public static TerminalActions getInstance(boolean asynchronous) {
        return new TerminalActions(asynchronous);
    }

    /**
     * Returns a local terminal with the given asynchronous and verbose behavior.
     */
    public static TerminalActions getInstance(boolean asynchronous, boolean verbose) {
        return new TerminalActions(asynchronous, verbose, false);
    }

    /**
     * Returns a local terminal with the given asynchronous, verbose and internal (unreported)
     * behavior.
     */
    public static TerminalActions getInstance(boolean asynchronous, boolean verbose, boolean isInternal) {
        return new TerminalActions(asynchronous, verbose, isInternal);
    }

    /**
     * Creates a remote terminal actions instance that reuses the same SSH session
     * for multiple command executions until {@link #quit()} is called.
     *
     * @param sshHostName          the IP address or host name for the remote machine
     * @param sshPortNumber        the SSH service port on the target machine
     * @param sshUsername          the username used to access the target machine
     * @param sshKeyFileFolderName the directory that holds the SSH key file
     * @param sshKeyFileName       the SSH key file name
     * @return a reusable remote {@link TerminalActions} instance
     */
    public static TerminalActions getRemoteInstance(String sshHostName, int sshPortNumber, String sshUsername,
                                                    String sshKeyFileFolderName, String sshKeyFileName) {
        return getRemoteInstance(sshHostName, sshPortNumber, sshUsername, sshKeyFileFolderName, sshKeyFileName, false);
    }

    /**
     * Creates a reusable remote terminal that optionally streams command output lines
     * to discrete logs while the remote command is still running.
     *
     * @param sshHostName          the IP address or host name for the remote machine
     * @param sshPortNumber        the SSH service port on the target machine
     * @param sshUsername          the username used to access the target machine
     * @param sshKeyFileFolderName the directory that holds the SSH key file
     * @param sshKeyFileName       the SSH key file name
     * @param verbose              when {@code true}, each output line is logged as it is read
     * @return a reusable remote {@link TerminalActions} instance
     */
    public static TerminalActions getRemoteInstance(String sshHostName, int sshPortNumber, String sshUsername,
                                                    String sshKeyFileFolderName, String sshKeyFileName, boolean verbose) {
        TerminalActions terminalActions = getRemoteInstance(SshConnectionOptions.fromKeyFile(sshHostName, sshPortNumber, sshUsername,
                sshKeyFileFolderName, sshKeyFileName, verbose));
        terminalActions.sshKeyFileFolderName = sshKeyFileFolderName;
        terminalActions.sshKeyFileName = sshKeyFileName;
        return terminalActions;
    }

    /**
     * Creates a reusable remote terminal from {@link SshConnectionOptions}.
     *
     * @param options validated SSH connection options
     * @return a reusable remote {@link TerminalActions} instance
     */
    public static TerminalActions getRemoteInstance(SshConnectionOptions options) {
        options.validate();
        TerminalActions terminalActions = new TerminalActions();
        terminalActions.sshConnectionOptions = options;
        terminalActions.sshHostName = options.getHost();
        terminalActions.sshPortNumber = options.getPort();
        terminalActions.sshUsername = options.getUsername();
        if (options.getPrivateKey() != null) {
            Path privateKey = options.getPrivateKey();
            Path parent = privateKey.getParent();
            terminalActions.sshKeyFileFolderName = parent == null ? "" : parent.toString();
            if (!terminalActions.sshKeyFileFolderName.isEmpty()
                    && !terminalActions.sshKeyFileFolderName.endsWith(File.separator)) {
                terminalActions.sshKeyFileFolderName += File.separator;
            }
            terminalActions.sshKeyFileName = privateKey.getFileName().toString();
        }
        terminalActions.reuseRemoteSession = true;
        terminalActions.verbose = options.isVerbose();
        return terminalActions;
    }

    private static String redactTerminalLogForReporting(String value) {
        if (value == null || value.isEmpty()) {
            return value;
        }
        String redacted = redactUriCredentialsFromTerminalLog(value);
        redacted = TERMINAL_LOG_BEARER_PATTERN.matcher(redacted).replaceAll("authorization: ***");
        return TERMINAL_LOG_SECRET_PATTERN.matcher(redacted).replaceAll("$1=***");
    }

    private static String redactUriCredentialsFromTerminalLog(String value) {
        String redacted = TERMINAL_LOG_URI_CREDENTIALS_PATTERN.matcher(value).replaceAll("$1***:***@");
        try {
            URI uri = URI.create(redacted);
            String userInfo = uri.getUserInfo();
            if (userInfo != null && !userInfo.isEmpty()) {
                return redacted.replace(userInfo + "@", "***:***@");
            }
        } catch (IllegalArgumentException ignored) {
            // keep value when the string is not a standalone URI
        }
        return redacted;
    }

    private static String reportActionResult(String actionName, String testData, String log, Boolean passFailStatus, Exception... rootCauseException) {
        actionName = actionName.substring(0, 1).toUpperCase() + actionName.substring(1);
        String redactedTestData = redactTerminalLogForReporting(testData);
        String redactedLog = redactTerminalLogForReporting(log);
        String message;
        if (Boolean.TRUE.equals(passFailStatus)) {
            message = "Terminal action \"" + actionName + "\" completed.";
        } else {
            message = "Terminal action \"" + actionName + "\" failed.";
        }

        List<List<Object>> attachments = new ArrayList<>();
        if (redactedTestData != null && redactedTestData.length() >= 500) {
            List<Object> actualValueAttachment = Arrays.asList("Terminal Action Test Data - " + actionName,
                    "Actual Value", redactedTestData);
            attachments.add(actualValueAttachment);
        } else if (redactedTestData != null && !redactedTestData.isEmpty()) {
            message = message + " Input: \"" + redactedTestData + "\".";
        }

        if (redactedLog != null && !redactedLog.trim().isEmpty()) {
            attachments.add(Arrays.asList("Terminal Action Actual Result", "Command Log", redactedLog));
        }

        if (rootCauseException != null && rootCauseException.length >= 1) {
            List<Object> actualValueAttachment = Arrays.asList("Terminal Action Exception - " + actionName,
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

    /**
     * Returns whether this terminal runs commands on a remote host over SSH or in a Docker
     * container.
     */
    public boolean isRemoteTerminal() {
        return !sshHostName.isEmpty();
    }

    /**
     * @deprecated Docker-wrapped terminal execution is deprecated for removal.
     */
    @Deprecated(since = "10.2.20260614", forRemoval = true)
    public boolean isDockerizedTerminal() {
        return hasDockerTarget();
    }

    /**
     * Runs the given commands in order and returns their combined output.
     */
    public String performTerminalCommands(List<String> commands) {
        return performTerminalCommands(commands, Collections.emptyMap());
    }

    /**
     * Executes one or more terminal commands with the supplied environment variables.
     *
     * <p>For local terminals the variables are added to the spawned process environment.
     * For remote terminals they are sent as SSH {@code env} requests, which only take
     * effect when the SSH server allows them (for example via {@code AcceptEnv} in
     * {@code sshd_config}); otherwise they are silently ignored by the server.
     * Docker-wrapped terminal execution is deprecated and not extended for environment
     * variables.</p>
     *
     * @param commands             the commands to execute
     * @param environmentVariables the environment variables to expose to the command
     * @return the command output log
     */
    public String performTerminalCommands(List<String> commands, Map<String, String> environmentVariables) {
        List<String> internalCommands = getValidCommands(commands);

        // Build long command and refactor for dockerized execution if needed
        String longCommand = buildLongCommand(internalCommands);
        List<String> commandsToExecute = hasDockerTarget() && !isRemoteTerminal()
                ? Collections.singletonList(longCommand)
                : internalCommands;

        // Perform command
        List<String> exitLogs = isRemoteTerminal() ? executeRemoteCommand(longCommand, environmentVariables) : executeLocalCommand(commandsToExecute, longCommand, environmentVariables);
        String log = exitLogs.get(0);
        String exitStatus = exitLogs.get(1);

        // Prepare final log message
        StringBuilder reportMessage = new StringBuilder();
        if (!sshHostName.isEmpty()) {
            reportMessage.append("Host Name: \"").append(sshHostName).append("\"");
            reportMessage.append(" | SSH Port Number: \"").append(sshPortNumber).append("\"");
            reportMessage.append(" | SSH Username: \"").append(sshUsername).append("\"");
        } else {
            reportMessage.append("Host Name: \"" + "localHost" + "\"");
        }
        if (sshKeyFileName != null && !sshKeyFileName.isEmpty()) {
            reportMessage.append(" | Key File: \"").append(sshKeyFileFolderName).append(sshKeyFileName).append("\"");
        }
        reportMessage.append(" | Command: \"").append(longCommand).append("\"");
        reportMessage.append(" | Exit Status: \"").append(exitStatus).append("\"");

        if (log != null) {
            if (!isInternal)
                passAction(reportMessage.toString(), log);
            return log;
        } else {
            return "";
        }
    }

    /**
     * Runs one command and returns its output.
     */
    public String performTerminalCommand(String command) {
        return performTerminalCommands(Collections.singletonList(command));
    }

    /**
     * Executes a terminal command with the supplied environment variables.
     *
     * @param command              the command to execute
     * @param environmentVariables the environment variables to expose to the command
     * @return the command output log
     * @see #performTerminalCommands(List, Map)
     */
    public String performTerminalCommand(String command, Map<String, String> environmentVariables) {
        return performTerminalCommands(Collections.singletonList(command), environmentVariables);
    }

    /**
     * Executes a remote SSH command and returns structured stdout, stderr, and exit code.
     *
     * <p>Requires a reusable remote terminal created through
     * {@link com.shaft.driver.SHAFT.CLI#remoteTerminal(String, int, String, String, String)}.
     * Non-zero remote exit codes are returned in the result and do not fail the action by themselves.</p>
     *
     * @param command the remote command to execute
     * @return structured command result with unredacted stream content for assertions
     */
    public SshCommandResult performSshCommand(String command) {
        return performSshCommand(command, Collections.emptyMap());
    }

    /**
     * Executes a remote SSH command with environment variables and returns structured output.
     *
     * @param command              the remote command to execute
     * @param environmentVariables remote environment variables sent as SSH {@code env} requests
     * @return structured command result with unredacted stream content for assertions
     * @see #performSshCommand(String)
     */
    public SshCommandResult performSshCommand(String command, Map<String, String> environmentVariables) {
        verifyReusableRemoteSessionFeature();
        if (command == null || command.isBlank()) {
            failAction("SSH command", new IllegalArgumentException("SSH command must not be blank."));
        }
        return executeRemoteSshCommand(command, environmentVariables);
    }

    /**
     * Executes multiple remote SSH commands sequentially on the same reusable session.
     *
     * @param commands             the remote commands to execute in order
     * @param environmentVariables remote environment variables sent as SSH {@code env} requests
     * @return one structured result per command
     */
    public List<SshCommandResult> performSshCommands(List<String> commands, Map<String, String> environmentVariables) {
        verifyReusableRemoteSessionFeature();
        List<String> internalCommands = getValidCommands(commands);
        List<SshCommandResult> results = new ArrayList<>(internalCommands.size());
        for (String command : internalCommands) {
            results.add(executeRemoteSshCommand(command, environmentVariables));
        }
        return results;
    }

    private List<String> getValidCommands(List<String> commands) {
        if (commands == null || commands.isEmpty()) {
            failAction("Terminal command", new IllegalArgumentException("At least one terminal command must be provided."));
        }
        return commands.stream()
                .map(command -> {
                    if (command == null || command.isBlank()) {
                        failAction("Terminal command", new IllegalArgumentException("Terminal command must not be blank."));
                    }
                    return command;
                })
                .toList();
    }

    /**
     * Executes a terminal command and returns this terminal actions instance for fluent chaining.
     *
     * @param command the command to execute
     * @return this {@link TerminalActions} instance
     */
    public TerminalActions executeTerminalCommand(String command) {
        performTerminalCommand(command);
        return this;
    }

    /**
     * Uploads a local file to the connected remote host over SFTP.
     *
     * <p>Requires a remote terminal created through a remote SSH constructor or
     * {@link com.shaft.driver.SHAFT.CLI#remoteTerminal(String, int, String, String, String)}.
     * Docker-wrapped remote terminals are not supported; use {@link #performTerminalCommand(String)}
     * for file operations inside a container.</p>
     *
     * @param localFilePath  relative or absolute path to the local source file
     * @param remoteFilePath destination path on the remote host
     * @return the remote destination path for assertions
     */
    public String uploadFile(String localFilePath, String remoteFilePath) {
        return performSftpTransfer(SftpTransferDirection.UPLOAD, localFilePath, remoteFilePath);
    }

    /**
     * Downloads a file from the connected remote host over SFTP.
     *
     * @param remoteFilePath source path on the remote host
     * @param localFilePath  relative or absolute destination path on the local machine
     * @return the local absolute destination path for assertions
     */
    public String downloadFile(String remoteFilePath, String localFilePath) {
        return performSftpTransfer(SftpTransferDirection.DOWNLOAD, remoteFilePath, localFilePath);
    }

    /**
     * Forwards a local port through the reusable SSH session to a remote host and port.
     *
     * <p>Use {@code 0} for {@code localPort} to let JSch assign an available local port.
     * Active forwards are removed when {@link #quit()} is called.</p>
     *
     * @param localPort  local bind port, or {@code 0} for an ephemeral local port
     * @param remoteHost remote target host as seen from the SSH server
     * @param remotePort remote target port
     * @return the bound local port as a string
     */
    public String forwardLocalPort(int localPort, String remoteHost, int remotePort) {
        verifyReusableRemoteSessionFeature();
        String testData = "Host Name: \"" + sshHostName + "\" | Local Port: \"" + localPort
                + "\" | Remote Host: \"" + remoteHost + "\" | Remote Port: \"" + remotePort + "\"";
        Session remoteSession = getRemoteSession();
        try {
            int assignedPort = remoteSession.setPortForwardingL(localPort, remoteHost, remotePort);
            activeLocalPortForwards.add(assignedPort);
            passAction(testData, "Forwarded local port \"" + assignedPort + "\" to \"" + remoteHost + ":" + remotePort + "\"");
            return String.valueOf(assignedPort);
        } catch (JSchException exception) {
            failAction(testData, exception);
            return "";
        }
    }

    /**
     * Forwards a remote port through the reusable SSH session to a local host and port.
     *
     * <p>Remote port forwarding may require server-side SSH configuration. Active forwards are
     * removed when {@link #quit()} is called.</p>
     *
     * @param remotePort remote bind port on the SSH server
     * @param localHost  local target host as seen from the SSH client machine
     * @param localPort  local target port
     * @return the remote bind port as a string
     */
    public String forwardRemotePort(int remotePort, String localHost, int localPort) {
        verifyReusableRemoteSessionFeature();
        String testData = "Host Name: \"" + sshHostName + "\" | Remote Port: \"" + remotePort
                + "\" | Local Host: \"" + localHost + "\" | Local Port: \"" + localPort + "\"";
        Session remoteSession = getRemoteSession();
        try {
            remoteSession.setPortForwardingR(remotePort, localHost, localPort);
            activeRemotePortForwards.add(remotePort);
            passAction(testData, "Forwarded remote port \"" + remotePort + "\" to \"" + localHost + ":" + localPort + "\"");
            return String.valueOf(remotePort);
        } catch (JSchException exception) {
            failAction(testData, exception);
            return "";
        }
    }

    /**
     * Returns the underlying JSch session for advanced remote terminal usage.
     *
     * <p>Only available for reusable remote terminals created through
     * {@link com.shaft.driver.SHAFT.CLI#remoteTerminal(String, int, String, String, String)}.</p>
     *
     * @return the connected reusable JSch session
     */
    public Session getJschSession() {
        verifyReusableRemoteSessionFeature();
        return getRemoteSession();
    }

    /**
     * Opens an experimental interactive shell channel on the reusable remote SSH session.
     *
     * <p>Use {@link SshShellSession#readUntil(Pattern)} and {@link SshShellSession#sendLine(String)}
     * for prompt-driven flows. Prefer {@link #performTerminalCommand(String)} or
     * {@link #performSshCommand(String)} for one-shot remote commands.</p>
     *
     * @param options shell and PTY options
     * @return a managed shell session that should be closed when finished
     */
    public SshShellSession openShell(SshShellOptions options) {
        verifyReusableRemoteSessionFeature();
        if (options == null) {
            failAction("SSH shell", new IllegalArgumentException("SSH shell options must not be null."));
        }
        try {
            SshShellSession shellSession = SshShellSession.openOnSession(
                    this, getRemoteSession(), options, getRemoteSessionTimeoutMillis());
            registerShellSession(shellSession);
            return shellSession;
        } catch (JSchException | IOException exception) {
            failAction("SSH shell", exception);
            return null;
        }
    }

    /**
     * Disconnects any reusable SSH session owned by this terminal actions instance.
     *
     * <p>This method is safe to call before the first remote command is executed and is a no-op
     * for local terminals or ephemeral remote terminals.</p>
     */
    public synchronized void quit() {
        closeOpenShellSessions();
        cancelReusableSessionTimeoutTask();
        if (reusableRemoteSession != null && reusableRemoteSession.isConnected()) {
            clearPortForwards(reusableRemoteSession);
            reusableRemoteSession.disconnect();
        }
        reusableRemoteSession = null;
        activeLocalPortForwards.clear();
        activeRemotePortForwards.clear();
        if (reusableSessionTimeoutScheduler != null) {
            reusableSessionTimeoutScheduler.shutdown();
            reusableSessionTimeoutScheduler = null;
        }
    }

    /**
     * Closes the reusable remote SSH session by delegating to {@link #quit()}.
     */
    @Override
    public synchronized void close() {
        quit();
    }

    private void passAction(String actionName, String testData, String log) {
        reportActionResult(actionName, testData, log, true);
    }

    private void passAction(String testData, String log) {
        String actionName = Thread.currentThread().getStackTrace()[2].getMethodName();
        passAction(actionName, testData, log);
    }

    private void failAction(String actionName, String testData, Exception... rootCauseException) {
        Exception cause = getRootCauseException(testData, rootCauseException);
        String message = reportActionResult(actionName, testData, null, false, cause);
        FailureReporter.fail(TerminalActions.class, message, cause);
    }

    private void failAction(String testData, Exception... rootCauseException) {
        String actionName = Thread.currentThread().getStackTrace()[2].getMethodName();
        failAction(actionName, testData, rootCauseException);
    }

    private Exception getRootCauseException(String testData, Exception... rootCauseException) {
        if (rootCauseException != null && rootCauseException.length > 0 && rootCauseException[0] != null) {
            return rootCauseException[0];
        }
        return new IllegalStateException(testData == null || testData.isBlank() ? "Terminal action failed." : testData);
    }

    private Session createSSHsession() {
        if (sshConnectionOptions != null) {
            return createOptionsBackedSshSession(sshConnectionOptions);
        }
        return createLegacySshSession();
    }

    private Session createLegacySshSession() {
        Session session = null;
        String testData = sshHostName + ", " + sshPortNumber + ", " + sshUsername + ", " + sshKeyFileFolderName + ", "
                + sshKeyFileName;
        try {
            Properties config = new Properties();
            config.put("StrictHostKeyChecking", "no");
            JSch jsch = new JSch();
            if (sshKeyFileName != null && !sshKeyFileName.isEmpty()) {
                jsch.addIdentity(FileActions.getInstance(true).getAbsolutePath(sshKeyFileFolderName, sshKeyFileName));
            }
            session = jsch.getSession(sshUsername, sshHostName, sshPortNumber);
            session.setConfig(config);
            configureRemoteSshKeepAlive(session);
            session.connect();
            ReportManager.logDiscrete("Created SSH session for " + sshUsername + "@" + sshHostName + ":" + sshPortNumber + ".");
        } catch (JSchException rootCauseException) {
            failAction(testData, rootCauseException);
        }
        return session;
    }

    private Session createOptionsBackedSshSession(SshConnectionOptions options) {
        Session session = null;
        String testData = options.toRedactedDescription();
        try {
            JSch jsch = new JSch();
            if (options.getKnownHosts() != null) {
                jsch.setKnownHosts(options.getKnownHosts().toString());
            }
            if (options.getPrivateKey() != null) {
                String privateKeyPath = options.getPrivateKey().toString();
                if (options.getPrivateKeyPassphrase() != null && !options.getPrivateKeyPassphrase().isBlank()) {
                    jsch.addIdentity(privateKeyPath, options.getPrivateKeyPassphrase());
                } else {
                    jsch.addIdentity(privateKeyPath);
                }
            }
            session = jsch.getSession(options.getUsername(), options.getHost(), options.getPort());
            Properties config = new Properties();
            config.put("StrictHostKeyChecking", options.isStrictHostKeyChecking() ? "yes" : "no");
            options.getExtraJschConfig().forEach(config::put);
            session.setConfig(config);
            if (options.getPassword() != null && !options.getPassword().isBlank()) {
                session.setPassword(options.getPassword());
            }
            UserInfo userInfo = createUserInfo(options);
            if (userInfo != null) {
                session.setUserInfo(userInfo);
            }
            configureRemoteSshKeepAlive(session);
            session.connect();
            ReportManager.logDiscrete("Created SSH session for " + options.getUsername() + "@"
                    + options.getHost() + ":" + options.getPort() + ".");
        } catch (JSchException rootCauseException) {
            failAction(testData, rootCauseException);
        }
        return session;
    }

    private UserInfo createUserInfo(SshConnectionOptions options) {
        boolean needsUserInfo = (options.getPrivateKeyPassphrase() != null && !options.getPrivateKeyPassphrase().isBlank())
                || options.getKeyboardInteractive() != null;
        if (!needsUserInfo) {
            return null;
        }
        return new SshUserInfo(options);
    }

    private static final class SshUserInfo implements UserInfo, UIKeyboardInteractive {
        private final SshConnectionOptions options;

        private SshUserInfo(SshConnectionOptions options) {
            this.options = options;
        }

        @Override
        public String getPassphrase() {
            return options.getPrivateKeyPassphrase();
        }

        @Override
        public String getPassword() {
            return options.getPassword();
        }

        @Override
        public boolean promptPassword(String message) {
            return false;
        }

        @Override
        public boolean promptPassphrase(String message) {
            return false;
        }

        @Override
        public boolean promptYesNo(String message) {
            return false;
        }

        @Override
        public void showMessage(String message) {
            // no interactive console in automated tests
        }

        @Override
        public String[] promptKeyboardInteractive(String destination, String name, String instruction,
                                                  String[] prompt, boolean[] echo) {
            if (options.getKeyboardInteractive() == null) {
                return new String[prompt.length];
            }
            return options.getKeyboardInteractive().respond(destination, name, instruction, prompt, echo);
        }
    }

    private void configureRemoteSshKeepAlive(Session session) throws JSchException {
        int intervalSeconds = com.shaft.properties.internal.Properties.timeouts.sshServerAliveInterval();
        if (intervalSeconds > 0) {
            session.setServerAliveInterval(intervalSeconds * 1000);
        }
    }

    private synchronized Session getRemoteSession() {
        if (!reuseRemoteSession) {
            return createSSHsession();
        }
        if (reusableRemoteSession == null || !reusableRemoteSession.isConnected()) {
            reusableRemoteSession = createSSHsession();
        }
        scheduleReusableSessionTimeout();
        return reusableRemoteSession;
    }

    private synchronized void scheduleReusableSessionTimeout() {
        long sessionTimeoutMinutes = com.shaft.properties.internal.Properties.timeouts.shellSessionTimeout();
        if (sessionTimeoutMinutes <= 0) {
            return;
        }

        if (reusableSessionTimeoutScheduler == null || reusableSessionTimeoutScheduler.isShutdown()) {
            reusableSessionTimeoutScheduler = Executors.newSingleThreadScheduledExecutor(getReusableSessionTimeoutThreadFactory());
        }
        cancelReusableSessionTimeoutTask();
        reusableSessionTimeoutTask = reusableSessionTimeoutScheduler.schedule(this::quit, sessionTimeoutMinutes, TimeUnit.MINUTES);
    }

    private ThreadFactory getReusableSessionTimeoutThreadFactory() {
        return runnable -> {
            Thread thread = new Thread(runnable, "SHAFT-CLI-Reusable-Session-Timeout");
            thread.setDaemon(true);
            return thread;
        };
    }

    private synchronized void cancelReusableSessionTimeoutTask() {
        if (reusableSessionTimeoutTask != null) {
            reusableSessionTimeoutTask.cancel(false);
            reusableSessionTimeoutTask = null;
        }
    }

    private void disconnectRemoteSessionIfEphemeral(Session session) {
        if (!reuseRemoteSession && session != null && session.isConnected()) {
            session.disconnect();
        }
    }

    private enum SftpTransferDirection {
        UPLOAD,
        DOWNLOAD
    }

    private String performSftpTransfer(SftpTransferDirection direction, String sourcePath, String destinationPath) {
        verifyRemoteSftpTerminal();
        String localPath;
        String remotePath;
        if (direction == SftpTransferDirection.UPLOAD) {
            // upload sources may live under the test data folder, so reuse SHAFT path resolution
            localPath = FileActions.getInstance(true).getAbsolutePath(sourcePath);
            remotePath = destinationPath;
        } else {
            remotePath = sourcePath;
            // download destinations are saved exactly where the caller asks, relative to the project directory
            localPath = new File(destinationPath).getAbsolutePath();
        }

        String testData = "Host Name: \"" + sshHostName + "\" | SSH Port Number: \"" + sshPortNumber
                + "\" | SSH Username: \"" + sshUsername + "\" | Local Path: \"" + localPath
                + "\" | Remote Path: \"" + remotePath + "\"";

        if (direction == SftpTransferDirection.UPLOAD && !Files.isRegularFile(Path.of(localPath))) {
            failAction(testData, new IOException("Local file does not exist: \"" + localPath + "\""));
        }

        if (direction == SftpTransferDirection.DOWNLOAD) {
            Path localDestination = Path.of(localPath);
            Path parentDirectory = localDestination.getParent();
            if (parentDirectory != null) {
                FileActions.getInstance(true).createFolder(parentDirectory.toString());
            }
        }

        Session remoteSession = getRemoteSession();
        ChannelSftp sftpChannel = null;
        try {
            sftpChannel = openSftpChannel(remoteSession);
            if (direction == SftpTransferDirection.UPLOAD) {
                sftpChannel.put(localPath, remotePath);
                passAction(testData, "Uploaded file to \"" + remotePath + "\"");
                return remotePath;
            }
            sftpChannel.get(remotePath, localPath);
            passAction(testData, "Downloaded file to \"" + localPath + "\"");
            return localPath;
        } catch (JSchException | SftpException exception) {
            failAction(testData, exception);
            return "";
        } finally {
            disconnectSftpChannel(sftpChannel);
            disconnectRemoteSessionIfEphemeral(remoteSession);
        }
    }

    private void verifyRemoteSftpTerminal() {
        if (!isRemoteTerminal()) {
            failAction("SFTP file transfer",
                    new IllegalStateException("SFTP is only supported for remote SSH terminals."));
        }
        if (hasDockerTarget()) {
            failAction("SFTP file transfer", new IllegalStateException(
                    "SFTP operates on the remote host filesystem. Use performTerminalCommand(...) for dockerized remote terminals."));
        }
    }

    private ChannelSftp openSftpChannel(Session session) throws JSchException {
        int sessionTimeout = Math.toIntExact(TimeUnit.MINUTES.toMillis(com.shaft.properties.internal.Properties.timeouts.shellSessionTimeout()));
        session.setTimeout(sessionTimeout);
        ChannelSftp sftpChannel = (ChannelSftp) session.openChannel("sftp");
        sftpChannel.connect();
        return sftpChannel;
    }

    private void disconnectSftpChannel(ChannelSftp sftpChannel) {
        if (sftpChannel != null && sftpChannel.isConnected()) {
            sftpChannel.disconnect();
        }
    }

    private void verifyReusableRemoteSessionFeature() {
        if (!isRemoteTerminal()) {
            failAction("Reusable remote SSH feature",
                    new IllegalStateException("This feature is only supported for remote SSH terminals."));
        }
        if (hasDockerTarget()) {
            failAction("Reusable remote SSH feature", new IllegalStateException(
                    "This feature operates on the remote host SSH session. Use performTerminalCommand(...) for dockerized remote terminals."));
        }
        if (!reuseRemoteSession) {
            failAction("Reusable remote SSH feature", new IllegalStateException(
                    "This feature requires a reusable remote terminal. Use SHAFT.CLI.remoteTerminal(...)."));
        }
    }

    private int getRemoteSessionTimeoutMillis() {
        return Math.toIntExact(TimeUnit.MINUTES.toMillis(com.shaft.properties.internal.Properties.timeouts.shellSessionTimeout()));
    }

    void registerShellSession(SshShellSession shellSession) {
        synchronized (this) {
            activeShellSessions.add(shellSession);
        }
    }

    int countActiveShellSessions() {
        synchronized (this) {
            return activeShellSessions.size();
        }
    }

    void logShellOpened() {
        ReportManager.logDiscrete("Opened SSH shell on " + sshUsername + "@" + sshHostName + ":" + sshPortNumber + ".");
    }

    private void closeOpenShellSessions() {
        List<SshShellSession> sessionsToClose;
        synchronized (this) {
            sessionsToClose = new ArrayList<>(activeShellSessions);
            activeShellSessions.clear();
        }
        for (SshShellSession shellSession : sessionsToClose) {
            shellSession.closeSilently();
        }
    }

    void unregisterShellSession(SshShellSession shellSession) {
        synchronized (this) {
            activeShellSessions.remove(shellSession);
        }
    }

    void failShellAction(String actionName, Exception cause) {
        failAction(actionName, cause);
    }

    void failShellReadTimeout(Pattern pattern, Duration timeout) {
        failAction("SSH shell read", new TimeoutException(
                "Timed out after " + timeout.toMillis() + " ms waiting for shell output matching pattern: "
                        + pattern.pattern()));
    }

    void logShellOutput(String chunk) {
        if (!verbose || chunk == null || chunk.isEmpty()) {
            return;
        }
        ReportManager.logDiscrete(redactTerminalLogForReporting(chunk));
    }

    String redactShellLog(String value) {
        return redactTerminalLogForReporting(value);
    }

    private void clearPortForwards(Session session) {
        for (Integer localPort : new ArrayList<>(activeLocalPortForwards)) {
            try {
                session.delPortForwardingL(localPort);
            } catch (Exception exception) {
                ReportManager.logDiscrete("Could not remove local port forward on port " + localPort + ": " + exception.getMessage());
            }
        }
        for (Integer remotePort : new ArrayList<>(activeRemotePortForwards)) {
            try {
                session.delPortForwardingR(remotePort);
            } catch (Exception exception) {
                ReportManager.logDiscrete("Could not remove remote port forward on port " + remotePort + ": " + exception.getMessage());
            }
        }
    }

    private String buildLongCommand(List<String> commands) {
        StringBuilder command = new StringBuilder();
        // build long command
        for (Iterator<String> i = commands.iterator(); i.hasNext(); ) {
            if (command.isEmpty()) {
                command.append(i.next());
            } else {
                command.append(" && ").append(i.next());
            }
        }

        // refactor long command for dockerized execution
        if (hasDockerTarget()) {
            command.insert(0, "docker exec -u " + dockerUsername + " -i " + dockerName + " timeout "
                    + com.shaft.properties.internal.Properties.timeouts.dockerCommandTimeoutSeconds() + " sh -c '");
            command.append("'");
        }
        return command.toString();
    }

    boolean hasDockerTarget() {
        return !dockerName.isEmpty();
    }

    private void applyLocalProcessEnvironment(ProcessBuilder processBuilder, Map<String, String> environmentVariables) {
        processBuilder.environment().put("JAVA_HOME", System.getProperty("java.home"));
        if (environmentVariables != null) {
            environmentVariables.forEach(processBuilder.environment()::put);
        }
    }

    private List<String> executeLocalCommand(List<String> commands, String longCommand, Map<String, String> environmentVariables) {
        StringBuilder logs = new StringBuilder();
        StringBuilder exitStatuses = new StringBuilder();
        // local execution
//        ReportManager.logDiscrete("Attempting to execute the following command locally. Command: \"" + longCommand + "\"");
        boolean isWindows = SystemUtils.IS_OS_WINDOWS;
        String directory;
        LinkedList<String> internalCommands;
        if (commands.size() > 1 && commands.getFirst().startsWith("cd ")) {
            directory = commands.getFirst().replace("cd ", "");
            internalCommands = new LinkedList<>(commands);
            internalCommands.removeFirst();
        } else {
            directory = System.getProperty("user.dir");
            internalCommands = new LinkedList<>(commands);
        }
        FileActions.getInstance(true).createFolder(directory.replace("\"", ""));
        String finalDirectory = directory;
        internalCommands.forEach(command -> {
            command = command.contains(".bat") && !command.contains(".\\") && !command.matches("(^.:\\\\.*$)") ? ".\\" + command : command;
            ReportManager.logDiscrete("Executing local command: \"" + redactTerminalLogForReporting(command) + "\".");
            try {
                if (Thread.currentThread().isInterrupted()) {
                    throw new InterruptedException("Current thread was interrupted before local command execution.");
                }
                ProcessBuilder pb = getProcessBuilder(command, finalDirectory, isWindows);
                applyLocalProcessEnvironment(pb, environmentVariables);
                if (!asynchronous) {
                    executeSynchronousLocalCommand(command, longCommand, logs, exitStatuses, pb);
                } else {
                    pb.redirectOutput(ProcessBuilder.Redirect.DISCARD);
                    pb.redirectError(ProcessBuilder.Redirect.DISCARD);
                    pb.start();
                    exitStatuses.append("asynchronous");
                }
            } catch (IOException exception) {
                failAction(longCommand, exception);
            } catch (InterruptedException exception) {
                Thread.currentThread().interrupt();
                failAction(longCommand, exception);
            }
        });
        return Arrays.asList(logs.toString().trim(), exitStatuses.toString());
    }

    private void executeSynchronousLocalCommand(String command, String longCommand, StringBuilder logs,
                                                StringBuilder exitStatuses, ProcessBuilder pb)
            throws IOException, InterruptedException {
        pb.redirectErrorStream(true);
        ExecutorService streamReader = Executors.newSingleThreadExecutor();
        Process localProcess = pb.start();
        try {
            Future<String> output = streamReader.submit(() -> readProcessStream(localProcess.getInputStream()));
            boolean completed = localProcess.waitFor(com.shaft.properties.internal.Properties.timeouts.shellSessionTimeout(), TimeUnit.MINUTES);
            if (!completed) {
                localProcess.destroyForcibly();
                logs.append(getCompletedOutput(output));
                failAction(longCommand, new TimeoutException("Terminal command timed out after "
                        + com.shaft.properties.internal.Properties.timeouts.shellSessionTimeout() + " minute(s): " + command));
            }
            logs.append(getCompletedOutput(output));
            exitStatuses.append(localProcess.exitValue());
        } finally {
            streamReader.shutdownNow();
        }
    }

    private String readProcessStream(InputStream stream) throws IOException {
        try (InputStreamReader isr = new InputStreamReader(stream);
             BufferedReader reader = new BufferedReader(isr)) {
            return readConsoleLogs(reader);
        }
    }

    private String getCompletedOutput(Future<String> output) {
        try {
            return output.get(1, TimeUnit.SECONDS);
        } catch (InterruptedException exception) {
            Thread.currentThread().interrupt();
            return "";
        } catch (ExecutionException | TimeoutException exception) {
            return "";
        }
    }

    private ProcessBuilder getProcessBuilder(String command, String finalDirectory, boolean isWindows) {
        ProcessBuilder pb = new ProcessBuilder();
        pb.directory(new File(finalDirectory));

        // https://stackoverflow.com/a/10954450/12912100
        if (isWindows) {
            if (asynchronous && verbose) {
                // Apply the execution policy to the spawned child PowerShell as well,
                // because Start-Process launches a separate process that does not inherit
                // the outer shell's command-line arguments.
                pb.command("powershell.exe", "-ExecutionPolicy", "Bypass", "Start-Process powershell.exe '-ExecutionPolicy Bypass -NoExit -WindowStyle Minimized -Command \"[Console]::Title = ''shaft-engine''; " + command + "\"'");
            } else {
                pb.command("powershell.exe", "-ExecutionPolicy", "Bypass", "-Command", command);
            }
        } else {
            pb.command("sh", "-c", command);
        }
        return pb;
    }

    private List<String> executeRemoteCommand(String longCommand, Map<String, String> environmentVariables) {
        RemoteCommandCapture capture = runRemoteExecChannel(longCommand, environmentVariables);
        return Arrays.asList(mergeRemoteCommandOutput(capture.stdout(), capture.stderr()), String.valueOf(capture.exitCode()));
    }

    private SshCommandResult executeRemoteSshCommand(String command, Map<String, String> environmentVariables) {
        long startedAt = System.nanoTime();
        RemoteCommandCapture capture = runRemoteExecChannel(command, environmentVariables);
        return reportSshCommandResult(command, capture, startedAt);
    }

    private SshCommandResult reportSshCommandResult(String command, RemoteCommandCapture capture, long startedAt) {
        long durationMillis = TimeUnit.NANOSECONDS.toMillis(System.nanoTime() - startedAt);
        SshCommandResult result = new SshCommandResult(command, capture.stdout(), capture.stderr(), capture.exitCode(), durationMillis);
        passAction(buildSshCommandReportMessage(result), buildSshCommandReportLog(result));
        return result;
    }

    private String buildSshCommandReportMessage(SshCommandResult result) {
        StringBuilder reportMessage = new StringBuilder();
        reportMessage.append("Host Name: \"").append(sshHostName).append("\"");
        reportMessage.append(" | SSH Port Number: \"").append(sshPortNumber).append("\"");
        reportMessage.append(" | SSH Username: \"").append(sshUsername).append("\"");
        if (sshKeyFileName != null && !sshKeyFileName.isEmpty()) {
            reportMessage.append(" | Key File: \"").append(sshKeyFileFolderName).append(sshKeyFileName).append("\"");
        }
        reportMessage.append(" | Command: \"").append(result.command()).append("\"");
        reportMessage.append(" | Exit Status: \"").append(result.exitCode()).append("\"");
        reportMessage.append(" | Duration (ms): \"").append(result.durationMillis()).append("\"");
        return reportMessage.toString();
    }

    private static String buildSshCommandReportLog(SshCommandResult result) {
        return mergeRemoteCommandOutput(result.stdout(), result.stderr());
    }

    private RemoteCommandCapture runRemoteExecChannel(String command, Map<String, String> environmentVariables) {
        int sessionTimeout = Math.toIntExact(TimeUnit.MINUTES.toMillis(com.shaft.properties.internal.Properties.timeouts.shellSessionTimeout()));
        ReportManager.logDiscrete("Executing remote command: \"" + redactTerminalLogForReporting(command) + "\".");
        Session remoteSession = getRemoteSession();
        if (remoteSession == null) {
            failAction(command, new IllegalStateException("Remote SSH session is not available."));
        }
        ChannelExec remoteChannelExecutor = null;
        try {
            remoteChannelExecutor = openRemoteExecChannel(remoteSession, command, environmentVariables, sessionTimeout);
            return readRemoteExecChannelOutput(remoteChannelExecutor, sessionTimeout);
        } catch (JSchException | IOException exception) {
            failAction(command, exception);
            return new RemoteCommandCapture("", "", -1);
        } finally {
            disconnectRemoteExecChannel(remoteChannelExecutor, remoteSession);
        }
    }

    private ChannelExec openRemoteExecChannel(Session remoteSession, String command, Map<String, String> environmentVariables,
                                              int sessionTimeout) throws JSchException {
        remoteSession.setTimeout(sessionTimeout);
        ChannelExec remoteChannelExecutor = (ChannelExec) remoteSession.openChannel("exec");
        remoteChannelExecutor.setCommand(command);
        if (environmentVariables != null) {
            environmentVariables.forEach(remoteChannelExecutor::setEnv);
        }
        return remoteChannelExecutor;
    }

    private RemoteCommandCapture readRemoteExecChannelOutput(ChannelExec remoteChannelExecutor, int sessionTimeout)
            throws IOException, JSchException {
        return captureRemoteCommandStreams(
                remoteChannelExecutor.getInputStream(),
                remoteChannelExecutor.getErrStream(),
                () -> remoteChannelExecutor.connect(sessionTimeout),
                remoteChannelExecutor::isClosed,
                remoteChannelExecutor::getExitStatus,
                sessionTimeout);
    }

    private void disconnectRemoteExecChannel(ChannelExec remoteChannelExecutor, Session remoteSession) {
        if (remoteChannelExecutor != null && remoteChannelExecutor.isConnected()) {
            remoteChannelExecutor.disconnect();
        }
        disconnectRemoteSessionIfEphemeral(remoteSession);
    }

    private RemoteCommandCapture captureRemoteCommandStreams(InputStream stdoutStream, InputStream stderrStream,
                                                             ThrowingRunnable connectAction,
                                                             BooleanSupplier channelClosed,
                                                             IntSupplier exitCodeSupplier,
                                                             long timeoutMillis)
            throws IOException, JSchException {
        ExecutorService streamReaders = Executors.newFixedThreadPool(2);
        try {
            Future<String> stdoutFuture = streamReaders.submit(() -> readProcessStream(stdoutStream));
            Future<String> stderrFuture = streamReaders.submit(() -> readProcessStream(stderrStream));
            connectAction.run();
            long deadline = System.currentTimeMillis() + timeoutMillis;
            String stdout = awaitRemoteStreamOutput(stdoutFuture, timeoutMillis);
            String stderr = awaitRemoteStreamOutput(stderrFuture, Math.max(0, deadline - System.currentTimeMillis()));
            awaitChannelClosed(channelClosed, deadline);
            return new RemoteCommandCapture(stdout, stderr, exitCodeSupplier.getAsInt());
        } finally {
            streamReaders.shutdownNow();
        }
    }

    private String awaitRemoteStreamOutput(Future<String> future, long timeoutMillis) {
        try {
            return future.get(Math.max(1, timeoutMillis), TimeUnit.MILLISECONDS);
        } catch (InterruptedException exception) {
            Thread.currentThread().interrupt();
            return "";
        } catch (ExecutionException | TimeoutException exception) {
            return "";
        }
    }

    private void awaitChannelClosed(BooleanSupplier channelClosed, long deadline) {
        long remaining = Math.max(0L, deadline - System.currentTimeMillis());
        Duration interval = Duration.ofMillis(50);
        Poller.await(Duration.ofMillis(remaining), interval, 1.0, interval, channelClosed);
    }

    private static String mergeRemoteCommandOutput(String stdout, String stderr) {
        if (stdout == null || stdout.isEmpty()) {
            return stderr == null ? "" : stderr;
        }
        if (stderr == null || stderr.isEmpty()) {
            return stdout;
        }
        return stdout + System.lineSeparator() + stderr;
    }

    @FunctionalInterface
    private interface ThrowingRunnable {
        void run() throws JSchException;
    }

    private record RemoteCommandCapture(String stdout, String stderr, int exitCode) {
    }

    private String readConsoleLogs(BufferedReader reader) throws IOException {
        StringBuilder logBuilder = new StringBuilder();
        if (reader != null) {
            String logLine;
            while ((logLine = reader.readLine()) != null) {
                if (verbose) {
                    ReportManager.logDiscrete(redactTerminalLogForReporting(logLine));
                }
                if (logBuilder.isEmpty()) {
                    logBuilder.append(logLine);
                } else {
                    logBuilder.append(System.lineSeparator()).append(logLine);
                }
            }
        }
        return logBuilder.toString();
    }
}
