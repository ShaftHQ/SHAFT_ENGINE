package com.shaft.dashboard.maven;

import com.shaft.dashboard.DashboardFacade;
import com.shaft.dashboard.server.AuthProviderFactory;
import org.apache.maven.plugin.AbstractMojo;
import org.apache.maven.plugin.MojoExecutionException;
import org.apache.maven.plugin.MojoFailureException;
import org.apache.maven.plugins.annotations.LifecyclePhase;
import org.apache.maven.plugins.annotations.Mojo;
import org.apache.maven.plugins.annotations.Parameter;
import org.jspecify.annotations.Nullable;

import java.io.File;
import java.io.PrintWriter;
import java.io.StringWriter;
import java.nio.file.Path;

/**
 * Starts the SHAFT Execution Dashboard HTTP server bound to the current Maven repository.
 * Usage: {@code mvn io.github.shafthq:shaft-dashboard-maven-plugin:start}.
 */
@Mojo(name = "start", defaultPhase = LifecyclePhase.NONE, threadSafe = true)
public final class StartDashboardMojo extends AbstractMojo {

    @Parameter(property = "shaft.dashboard.port", defaultValue = "18765")
    private int port = DashboardFacade.DEFAULT_PORT;

    @Parameter(property = "shaft.dashboard.bind", defaultValue = "127.0.0.1")
    private String bindAddress = AuthProviderFactory.DEFAULT_BIND_ADDRESS;

    @Parameter(property = "shaft.dashboard.authMode", defaultValue = "loopback")
    private String authMode = AuthProviderFactory.DEFAULT_AUTH_MODE;

    @Parameter(property = "shaft.dashboard.authConfig")
    private @Nullable File authConfig;

    @Parameter(property = "shaft.dashboard.noOpen", defaultValue = "false")
    private boolean noOpen;

    @Parameter(property = "shaft.dashboard.repo", defaultValue = "${project.basedir}")
    private @Nullable File repoDir;

    /** Creates the {@code start} Mojo. */
    public StartDashboardMojo() {
    }

    /** Executes the {@code start} goal using Maven's configured log writers. */
    @Override
    public void execute() throws MojoExecutionException, MojoFailureException {
        StringWriter errCapture = new StringWriter();
        PrintWriter out = DashboardMojoSupport.infoLogWriter(getLog());
        PrintWriter err = DashboardMojoSupport.lineWriter(line -> {
            errCapture.append(line).append('\n');
            getLog().error(line);
        });
        executeWithWriters(out, err, errCapture);
    }

    void configureForTest(
            File repoDir,
            int port,
            boolean noOpen,
            String bindAddress,
            String authMode,
            @Nullable File authConfig) {
        this.repoDir = repoDir;
        this.port = port;
        this.noOpen = noOpen;
        this.bindAddress = bindAddress;
        this.authMode = authMode;
        this.authConfig = authConfig;
    }

    void executeWithWriters(PrintWriter out, PrintWriter err, StringWriter errCapture)
            throws MojoExecutionException, MojoFailureException {
        if (port < 0 || port > 65535) {
            throw new MojoFailureException("Invalid port: " + port + " (expected 0..65535)");
        }
        Path root = DashboardMojoSupport.resolveRepoRoot(repoDir);
        Path authCfgPath = authConfig != null ? authConfig.toPath() : null;
        int rc = DashboardFacade.startServerAndBlock(
                root, port, noOpen, false, bindAddress, authMode, authCfgPath, out, err);
        if (rc == 2) {
            throw new MojoFailureException("Dashboard refused startup (exit 2): " + errCapture.toString().trim());
        }
        if (rc != 0) {
            throw new MojoExecutionException("Dashboard server exited with code " + rc + ": " + errCapture);
        }
    }
}
