package com.shaft.dashboard.maven;

import com.shaft.dashboard.DashboardFacade;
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
 * Executes a configured scheduled pipeline from {@code .shaft-dashboard/schedules.json} headlessly.
 * Usage: {@code mvn io.github.shafthq:shaft-dashboard-maven-plugin:run-schedule -Dshaft.dashboard.scheduleId=<id>}.
 */
@Mojo(name = "run-schedule", defaultPhase = LifecyclePhase.NONE, threadSafe = true)
public final class RunScheduleMojo extends AbstractMojo {

    @Parameter(property = "shaft.dashboard.scheduleId", required = true)
    private @Nullable String scheduleId;

    @Parameter(property = "shaft.dashboard.repo", defaultValue = "${project.basedir}")
    private @Nullable File repoDir;

    @Parameter(property = "shaft.dashboard.json", defaultValue = "false")
    private boolean json;

    /** Creates the {@code run-schedule} Mojo. */
    public RunScheduleMojo() {
    }

    /** Executes the configured pipeline schedule headlessly. */
    @Override
    public void execute() throws MojoExecutionException, MojoFailureException {
        if (scheduleId == null || scheduleId.isBlank()) {
            throw new MojoFailureException("Parameter 'scheduleId' (-Dshaft.dashboard.scheduleId) is required");
        }
        Path root = DashboardMojoSupport.resolveRepoRoot(repoDir);
        StringWriter errBuf = new StringWriter();
        PrintWriter out = DashboardMojoSupport.infoLogWriter(getLog());
        PrintWriter err = DashboardMojoSupport.lineWriter(line -> {
            errBuf.append(line).append('\n');
            getLog().error(line);
        });
        int rc = DashboardFacade.executeRunSchedule(root, scheduleId.trim(), json, out, err);
        if (rc == 2) {
            throw new MojoFailureException("Unknown or invalid schedule '" + scheduleId + "': " + errBuf);
        }
        if (rc != 0) {
            throw new MojoExecutionException("Scheduled pipeline '" + scheduleId + "' failed with exit code " + rc);
        }
    }

    void configureForTest(File repoDir, String scheduleId, boolean json) {
        this.repoDir = repoDir;
        this.scheduleId = scheduleId;
        this.json = json;
    }
}
