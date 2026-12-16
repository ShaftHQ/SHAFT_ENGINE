package com.shaft.dashboard.server;

import com.shaft.dashboard.cloud.CloudTargetResolver;
import com.shaft.dashboard.internal.DashboardProcessStreamer;
import com.shaft.dashboard.probe.SystemProbe;
import com.shaft.dashboard.properties.PropertiesStudio;
import com.shaft.dashboard.reporting.AllureBrander;
import com.shaft.dashboard.reporting.ReportMailer;
import com.shaft.dashboard.reporting.WebhookNotifier;
import com.shaft.dashboard.results.DoctorAnalyticsBridge;
import com.shaft.dashboard.results.HarWaterfallParser;
import com.shaft.dashboard.results.MediaStreamer;
import com.shaft.dashboard.results.ResultInspector;
import com.shaft.dashboard.runner.MatrixRunner;
import com.shaft.dashboard.runner.TestRunner;
import com.shaft.dashboard.scheduler.ScheduleManager;
import com.shaft.dashboard.secrets.SecretsStore;
import com.shaft.dashboard.setup.SetupManager;

import java.nio.file.Path;

/**
 * Isolated per-workspace service container ensuring zero cross-workspace leakage of
 * {@code .shaft-dashboard/} state, schedules, secrets, archives, or execution locks.
 */
final class WorkspaceContext {

    final Path repoRoot;
    final SecretsStore secretsStore;
    final DashboardProcessStreamer streamer;
    final SystemProbe systemProbe;
    final com.shaft.dashboard.catalog.SuiteCatalog suiteCatalog;
    final CloudTargetResolver cloudResolver;
    final ResultInspector resultInspector;
    final DoctorAnalyticsBridge doctorBridge;
    final MediaStreamer mediaStreamer;
    final HarWaterfallParser harParser;
    final AllureBrander allureBrander;
    final ReportMailer reportMailer;
    final WebhookNotifier webhookNotifier;
    final PropertiesStudio propertiesStudio;
    final TestRunner testRunner;
    final MatrixRunner matrixRunner;
    final SetupManager setupManager;
    final ScheduleManager scheduleManager;

    WorkspaceContext(Path repoRoot) {
        this.repoRoot = repoRoot.toAbsolutePath().normalize();
        this.secretsStore = new SecretsStore(this.repoRoot);
        this.streamer = new DashboardProcessStreamer(this.repoRoot);
        this.streamer.setRedactor(this.secretsStore::redact);
        this.systemProbe = new SystemProbe(this.repoRoot);
        this.suiteCatalog = new com.shaft.dashboard.catalog.SuiteCatalog(this.repoRoot);
        this.cloudResolver = new CloudTargetResolver(this.secretsStore);
        this.resultInspector = new ResultInspector(this.repoRoot);
        this.doctorBridge = new DoctorAnalyticsBridge(this.repoRoot);
        this.mediaStreamer = new MediaStreamer(this.repoRoot);
        this.harParser = new HarWaterfallParser(this.repoRoot);
        this.allureBrander = new AllureBrander(this.repoRoot);
        this.reportMailer = new ReportMailer(this.repoRoot, this.secretsStore);
        this.webhookNotifier = new WebhookNotifier(this.repoRoot, this.secretsStore);
        this.propertiesStudio = new PropertiesStudio(this.repoRoot);
        this.testRunner = new TestRunner(this.repoRoot, this.streamer, this.resultInspector, this.secretsStore);
        this.matrixRunner = new MatrixRunner(this.repoRoot, this.streamer, this.testRunner, this.resultInspector);
        this.setupManager = new SetupManager(this.repoRoot, this.streamer, this.systemProbe);
        this.scheduleManager = new ScheduleManager(
                this.repoRoot, this.testRunner, this.streamer, this.resultInspector,
                java.time.ZoneId.systemDefault(), this.setupManager);
    }

    void start() {
        scheduleManager.start();
    }

    void stop() {
        scheduleManager.stop();
        streamer.stopAllRunningTasks();
    }
}
