package com.shaft.capture.runtime;

import com.shaft.capture.CaptureFixtures;
import com.shaft.capture.format.CaptureJsonCodec;
import com.shaft.capture.model.CaptureSession;
import com.shaft.capture.model.Checkpoint;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.io.TempDir;

import java.io.IOException;
import java.nio.file.Files;
import java.nio.file.Path;
import java.time.Instant;
import java.util.List;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

class CaptureManagerLifecycleTest {
    @TempDir
    Path temp;

    @Test
    void managerRunsLifecycleThroughInjectedRecorder() {
        AtomicReference<FakeRecorder> recorderRef = new AtomicReference<>();
        CaptureManager manager = new CaptureManager(request -> {
            FakeRecorder recorder = new FakeRecorder(request);
            recorderRef.set(recorder);
            return recorder;
        });
        CaptureStartRequest request = request("capture.json");

        assertEquals(CaptureStatus.State.ACTIVE, manager.start(request).state());
        assertThrows(IllegalStateException.class, () -> manager.start(request));
        assertEquals(CaptureStatus.State.ACTIVE, manager.status().state());
        assertEquals(CaptureStatus.State.ACTIVE,
                manager.checkpoint("review", Checkpoint.CheckpointKind.USER_MARKER).state());
        assertEquals(1, recorderRef.get().checkpointCount);
        CaptureStatus stopped = manager.stop(false);
        assertEquals(CaptureStatus.State.COMPLETED, stopped.state());
        assertEquals(request.outputPath().toString(), stopped.outputPath());
        assertFalse(recorderRef.get().isBrowserAlive());
        assertEquals(CaptureStatus.State.COMPLETED, manager.stop(false).state());
        manager.close();
    }

    @Test
    void managerStopWarnsInsteadOfSilentlySucceedingWhenNoRecorderIsActiveInThisProcess() {
        CaptureManager neverStarted = new CaptureManager(FakeRecorder::new);

        CaptureStatus status = neverStarted.stop(false);

        assertEquals(CaptureStatus.State.NOT_RUNNING, status.state());
        assertTrue(status.warnings().stream().anyMatch(warning -> warning.contains("No active recording")),
                status.warnings().toString());
        neverStarted.close();
    }

    @Test
    void managerRejectsInactiveCheckpointAndInterruptsActiveRecorderOnClose() {
        AtomicReference<FakeRecorder> recorderRef = new AtomicReference<>();
        CaptureManager inactive = new CaptureManager(FakeRecorder::new);

        assertThrows(IllegalStateException.class,
                () -> inactive.checkpoint("review", Checkpoint.CheckpointKind.USER_MARKER));
        inactive.close();

        CaptureManager active = new CaptureManager(request -> {
            FakeRecorder recorder = new FakeRecorder(request);
            recorderRef.set(recorder);
            return recorder;
        });
        active.start(request("active.json"));
        active.close();

        assertEquals(1, recorderRef.get().interruptCount);
    }

    @Test
    void managerAcceptsRecorderCompletedFromBrowserUiAndAllowsNextSession() {
        AtomicReference<FakeRecorder> recorderRef = new AtomicReference<>();
        CaptureManager manager = new CaptureManager(request -> {
            FakeRecorder recorder = new FakeRecorder(request);
            recorderRef.set(recorder);
            return recorder;
        });

        assertEquals(CaptureStatus.State.ACTIVE, manager.start(request("first.json")).state());
        recorderRef.get().completeFromBrowserUi();
        assertEquals(CaptureStatus.State.COMPLETED, manager.status().state());
        assertEquals(CaptureStatus.State.COMPLETED, manager.stop(false).state());

        assertEquals(CaptureStatus.State.ACTIVE, manager.start(request("second.json")).state());
        assertEquals(CaptureStatus.State.COMPLETED, manager.stop(false).state());
        manager.close();
    }

    @Test
    void managerRejectsNullFactoryAndReleasesLockWhenRecorderStartFails() {
        assertThrows(IllegalArgumentException.class, () -> new CaptureManager(null));

        CaptureManager manager = new CaptureManager(FailingRecorder::new);
        assertThrows(IllegalStateException.class, () -> manager.start(request("failed.json")));
        assertEquals(CaptureStatus.State.STARTING, manager.status().state());
        manager.close();
    }

    @Test
    void managerReplacesExistingValidCaptureSessionOutputBeforeStart() throws Exception {
        Path existingSession = temp.resolve("existing.json");
        new CaptureJsonCodec().write(existingSession, CaptureSession.start(
                "stale-session",
                CaptureFixtures.STARTED,
                CaptureFixtures.browser()));
        CaptureManager manager = new CaptureManager(FakeRecorder::new);

        CaptureStatus status = manager.start(newCaptureRequest(existingSession));

        assertEquals(CaptureStatus.State.ACTIVE, status.state());
        assertEquals(CaptureStatus.State.COMPLETED, manager.stop(false).state());
        assertEquals(CaptureStatus.State.COMPLETED, manager.status().state());
        assertFalse(Files.exists(existingSession));
        manager.close();
    }

    private CaptureStartRequest newCaptureRequest(Path outputPath) {
        return new CaptureStartRequest(
                "https://example.test",
                CaptureBrowser.CHROME,
                outputPath,
                temp.resolve("runtime"),
                true);
    }

    @Test
    void managerRejectsSecondConcurrentSessionRegardlessOfApiCaptureFlag() {
        AtomicReference<FakeRecorder> recorderRef = new AtomicReference<>();
        CaptureManager manager = new CaptureManager(request -> {
            FakeRecorder recorder = new FakeRecorder(request);
            recorderRef.set(recorder);
            return recorder;
        });

        assertEquals(CaptureStatus.State.ACTIVE, manager.start(request("first.json")).state());
        IllegalStateException failure = assertThrows(IllegalStateException.class,
                () -> manager.start(apiCaptureRequest("second.json")));

        assertTrue(failure.getMessage().contains("already active"));
        assertEquals(CaptureStatus.State.ACTIVE, manager.status().state());
        manager.stop(false);
        manager.close();
    }

    private CaptureStartRequest apiCaptureRequest(String outputName) {
        NetworkCaptureOptions networkOptions = new NetworkCaptureOptions();
        return new CaptureStartRequest(
                "https://example.test",
                CaptureBrowser.CHROME,
                temp.resolve(outputName),
                temp.resolve("runtime"),
                true,
                new CaptureStartOptions(
                        "", "", "", "", "", "", "", false, false,
                        "", "", "", "", "", "", "", "",
                        java.time.Duration.ZERO, "", null, "", true, networkOptions));
    }

    @Test
    void managerRejectsPreexistingUnknownOutputFile() throws IOException {
        Path notCaptureSession = temp.resolve("other.json");
        Files.writeString(notCaptureSession, "not a capture session");

        CaptureManager manager = new CaptureManager(FakeRecorder::new);
        assertThrows(IllegalStateException.class, () -> manager.start(request("other.json")));
        assertEquals(CaptureStatus.State.STARTING, manager.status().state());
        manager.close();
    }

    private CaptureStartRequest request(String outputName) {
        return new CaptureStartRequest(
                "https://example.test",
                CaptureBrowser.CHROME,
                temp.resolve(outputName),
                temp.resolve("runtime"),
                true);
    }

    @Test
    void failedStopStillReleasesTheSessionSoNewStartsSucceed() {
        AtomicReference<WedgeableRecorder> recorderRef = new AtomicReference<>();
        CaptureManager manager = new CaptureManager(request -> {
            WedgeableRecorder recorder = new WedgeableRecorder(request);
            recorderRef.set(recorder);
            return recorder;
        });

        assertEquals(CaptureStatus.State.ACTIVE, manager.start(request("wedged.json")).state());
        // The field failure (issue #3429): the session file vanished, so the recorder's stop
        // throws. The manager must still release the session instead of reporting "already
        // active" to every later capture_start while capture_stop keeps throwing.
        recorderRef.get().wedgeStop();
        assertThrows(IllegalStateException.class, () -> manager.stop(false));

        assertEquals(CaptureStatus.State.ACTIVE, manager.start(request("fresh.json")).state());
        assertEquals(CaptureStatus.State.COMPLETED, manager.stop(false).state());
        manager.close();
    }

    @Test
    void startSelfHealsWhenActiveLookingRecorderCannotProveItsStatus() {
        AtomicReference<WedgeableRecorder> recorderRef = new AtomicReference<>();
        CaptureManager manager = new CaptureManager(request -> {
            WedgeableRecorder recorder = new WedgeableRecorder(request);
            recorderRef.set(recorder);
            return recorder;
        });

        assertEquals(CaptureStatus.State.ACTIVE, manager.start(request("wedged.json")).state());
        WedgeableRecorder wedged = recorderRef.get();
        wedged.wedgeStatus();

        CaptureStatus healed = manager.start(request("fresh.json"));

        assertEquals(CaptureStatus.State.ACTIVE, healed.state());
        assertEquals(1, wedged.interruptCountForTest(), "the dead recorder should be interrupted once");
        manager.stop(false);
        manager.close();
    }

    private static class WedgeableRecorder extends FakeRecorder {
        private boolean statusWedged;
        private boolean stopWedged;

        WedgeableRecorder(CaptureStartRequest request) {
            super(request);
        }

        void wedgeStatus() {
            statusWedged = true;
            stopWedged = true;
        }

        void wedgeStop() {
            stopWedged = true;
        }

        int interruptCountForTest() {
            return interruptCount;
        }

        @Override
        CaptureStatus status() {
            if (statusWedged) {
                throw new IllegalStateException("Capture session has not been started.");
            }
            return super.status();
        }

        @Override
        CaptureStatus stop(boolean discard) {
            if (stopWedged) {
                throw new IllegalStateException("Capture session has not been started.");
            }
            return super.stop(discard);
        }
    }

    private static class FakeRecorder extends ManagedCaptureRecorder {
        private final CaptureStartRequest request;
        private CaptureStatus.State state = CaptureStatus.State.STARTING;
        private int checkpointCount;
        int interruptCount;

        FakeRecorder(CaptureStartRequest request) {
            super(request);
            this.request = request;
        }

        @Override
        void start() {
            state = CaptureStatus.State.ACTIVE;
        }

        @Override
        CaptureStatus status() {
            return new CaptureStatus(
                    state,
                    "fake-session",
                    request.browser().name().toLowerCase(),
                    request.targetUrl(),
                    checkpointCount,
                    List.of(),
                    request.outputPath().toString(),
                    false,
                    ProcessHandle.current().pid(),
                    Instant.parse("2026-01-02T03:04:05Z"));
        }

        @Override
        void checkpoint(String description, Checkpoint.CheckpointKind kind) {
            checkpointCount++;
        }

        @Override
        CaptureStatus stop(boolean discard) {
            state = discard ? CaptureStatus.State.DISCARDED : CaptureStatus.State.COMPLETED;
            return status();
        }

        @Override
        CaptureStatus interrupt() {
            interruptCount++;
            state = CaptureStatus.State.INCOMPLETE;
            return status();
        }

        @Override
        List<com.shaft.capture.model.CaptureStep> deleteStep(String stepId) {
            return List.of();
        }

        @Override
        List<com.shaft.capture.model.CaptureStep> reorderStep(String stepId, String direction) {
            return List.of();
        }

        @Override
        boolean isBrowserAlive() {
            return state == CaptureStatus.State.ACTIVE;
        }

        void completeFromBrowserUi() {
            state = CaptureStatus.State.COMPLETED;
        }
    }

    @Test
    void captureStatusAndManagerSupportOverlayStopModesAndSteps() {
        CaptureStatus compat = new CaptureStatus(
                CaptureStatus.State.ACTIVE,
                "sess-1",
                "chrome",
                "https://example.test",
                0,
                com.shaft.capture.model.CaptureReadiness.State.READY,
                List.of(),
                "recordings/s.json",
                false,
                1L,
                Instant.parse("2026-01-02T03:04:05Z"),
                0,
                List.of(),
                0,
                List.of());
        assertFalse(compat.overlayStopRequested());
        CaptureStatus stopped = new CaptureStatus(
                CaptureStatus.State.ACTIVE,
                "sess-1",
                "chrome",
                "https://example.test",
                0,
                com.shaft.capture.model.CaptureReadiness.State.READY,
                List.of(),
                "recordings/s.json",
                false,
                1L,
                Instant.parse("2026-01-02T03:04:05Z"),
                0,
                List.of(),
                0,
                List.of(),
                true);
        assertTrue(stopped.overlayStopRequested());

        CaptureManager manager = new CaptureManager(FakeRecorder::new);
        assertEquals("assert", manager.setMode("assert"));
        assertEquals("paused", manager.setMode("paused"));
        assertEquals("record", manager.setMode("record"));
        assertThrows(IllegalStateException.class, () -> manager.deleteStep("1"));
        assertThrows(IllegalStateException.class, () -> manager.reorderStep("1", "up"));
        manager.close();

        Path storeFile = temp.resolve("steps-store.json");
        com.shaft.capture.storage.CaptureSessionStore store = new com.shaft.capture.storage.CaptureSessionStore(storeFile);
        store.start(new CaptureSession(
                CaptureSession.CURRENT_SCHEMA_VERSION,
                "store-sess",
                CaptureSession.SessionStatus.INCOMPLETE,
                CaptureFixtures.STARTED,
                null,
                CaptureFixtures.browser(),
                List.of(),
                List.of(),
                List.of(),
                new com.shaft.capture.model.RedactionSummary(0, 0, 0, java.util.Set.of()),
                java.util.Map.of()));
        var ev1 = new com.shaft.capture.model.CaptureEvent.ClickEvent(
                new com.shaft.capture.model.EventContext(
                        1, CaptureFixtures.STARTED, CaptureFixtures.page(),
                        com.shaft.capture.model.EventContext.ReplayStatus.NOT_REPLAYED, List.of(),
                        java.util.Map.of("clientActionId", tools.jackson.databind.node.StringNode.valueOf("act-1"))),
                CaptureFixtures.target(), com.shaft.capture.model.CaptureEvent.MouseButton.PRIMARY, 1);
        var ev2 = new com.shaft.capture.model.CaptureEvent.ClickEvent(
                new com.shaft.capture.model.EventContext(
                        2, CaptureFixtures.STARTED.plusMillis(50), CaptureFixtures.page(),
                        com.shaft.capture.model.EventContext.ReplayStatus.NOT_REPLAYED, List.of(),
                        java.util.Map.of("clientActionId", tools.jackson.databind.node.StringNode.valueOf("act-2"))),
                CaptureFixtures.target(), com.shaft.capture.model.CaptureEvent.MouseButton.PRIMARY, 1);
        store.append(ev1);
        store.append(ev2);
        ManagedCaptureRecorder realRecorder = new ManagedCaptureRecorder(request("steps-real.json"));
        assertThrows(IllegalStateException.class, () -> realRecorder.deleteStep("act-1"));
        assertThrows(IllegalStateException.class, () -> realRecorder.reorderStep("act-1", "up"));
        realRecorder.attachStoreForTest(store);
        realRecorder.setPaused(true);
        assertThrows(IllegalArgumentException.class, () -> realRecorder.deleteStep(""));
        assertThrows(IllegalArgumentException.class, () -> realRecorder.deleteStep("missing"));
        assertThrows(IllegalArgumentException.class, () -> realRecorder.reorderStep("", "up"));
        assertThrows(IllegalArgumentException.class, () -> realRecorder.reorderStep("act-1", "sideways"));
        assertThrows(IllegalArgumentException.class, () -> realRecorder.reorderStep("missing", "up"));
        assertEquals(2, realRecorder.reorderStep("act-2", "up").size());
        assertEquals(1, realRecorder.reorderStep("act-2", "down").get(0).sequence());
        assertEquals(1, realRecorder.deleteStep("act-1").size());

        CaptureManager fakeMgr = new CaptureManager(FakeRecorder::new);
        assertEquals(CaptureStatus.State.ACTIVE, fakeMgr.start(request("mgr-mode.json")).state());
        assertEquals("paused", fakeMgr.setMode("paused"));
        assertEquals("record", fakeMgr.setMode("record"));
        assertTrue(fakeMgr.deleteStep("x").isEmpty());
        assertTrue(fakeMgr.reorderStep("x", "up").isEmpty());
        assertEquals(CaptureStatus.State.COMPLETED, fakeMgr.stop(false).state());
        fakeMgr.close();
    }

    private static final class FailingRecorder extends FakeRecorder {
        FailingRecorder(CaptureStartRequest request) {
            super(request);
        }

        @Override
        void start() {
            throw new IllegalStateException("boom");
        }
    }
}
