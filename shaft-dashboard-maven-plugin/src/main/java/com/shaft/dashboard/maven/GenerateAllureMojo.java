package com.shaft.dashboard.maven;

import com.shaft.dashboard.DashboardFacade;
import org.apache.maven.plugin.AbstractMojo;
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
 * Generates a single-file Allure HTML report from workspace {@code allure-results/}.
 * Usage: {@code mvn io.github.shafthq:shaft-dashboard-maven-plugin:generate-allure}.
 */
@Mojo(name = "generate-allure", defaultPhase = LifecyclePhase.NONE, threadSafe = true)
public final class GenerateAllureMojo extends AbstractMojo {

    @Parameter(property = "shaft.dashboard.repo", defaultValue = "${project.basedir}")
    private @Nullable File repoDir;

    @Parameter(property = "shaft.dashboard.json", defaultValue = "false")
    private boolean json;

    /** Creates the {@code generate-allure} Mojo. */
    public GenerateAllureMojo() {
    }

    /** Generates the single-file Allure report for the configured repository root. */
    @Override
    public void execute() throws MojoFailureException {
        Path root = DashboardMojoSupport.resolveRepoRoot(repoDir);
        StringWriter errBuf = new StringWriter();
        PrintWriter out = DashboardMojoSupport.infoLogWriter(getLog());
        PrintWriter err = DashboardMojoSupport.lineWriter(line -> {
            errBuf.append(line).append('\n');
            getLog().error(line);
        });
        int rc = DashboardFacade.executeGenerateAllure(root, json, out, err);
        if (rc != 0) {
            throw new MojoFailureException("Allure generation failed (exit " + rc + "): " + errBuf.toString().trim());
        }
    }

    void configureForTest(File repoDir, boolean json) {
        this.repoDir = repoDir;
        this.json = json;
    }
}
