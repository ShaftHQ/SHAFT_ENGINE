(() => {
  const D = window.ShaftDash;
  const { state, apiPost, esc, formatElapsed, showToast, switchTab } = D;

  let hudTickTimer = null;

  function updateFloatingHud(lp) {
    const hud = document.getElementById('floating-run-hud');
    if (!hud) return;
    if (!lp || !lp.hasRun || state.hudDismissed) {
      hud.classList.add('hidden');
      stopHudTick();
      return;
    }
    hud.classList.remove('hidden');
    hud.classList.toggle('minimized', Boolean(state.hudMinimized));

    const dot = document.getElementById('hud-dot');
    const title = document.getElementById('hud-title');
    const badge = document.getElementById('hud-status-badge');
    const metrics = document.getElementById('hud-metrics');
    const stopBtn = document.getElementById('hud-stop-run');

    const active = Boolean(lp.active);
    dot?.classList.toggle('active', active);
    if (title) title.textContent = lp.taskName || 'Test Run';
    if (badge) {
      badge.textContent = lp.status || (active ? 'running' : 'done');
      badge.className = 'badge ' + (active ? 'badge-info' : (lp.status === 'succeeded' ? 'badge-ok' : 'badge-err'));
    }
    if (stopBtn) stopBtn.classList.toggle('hidden', !active);
    if (metrics) {
      const batch = lp.batchMode ? `Batch ${lp.batchIndex}/${lp.batchTotal} · ` : '';
      metrics.innerHTML = `${esc(batch)}Elapsed <strong>${formatElapsed(lp.elapsedSeconds)}</strong> · `
        + `Seen ${lp.testsSeen || 0} · Passed ${lp.passed || 0} · Failed ${lp.failed || 0}`;
    }

    if (active && !hudTickTimer) {
      hudTickTimer = setInterval(() => {
        if (state.liveProgress?.active && document.visibilityState === 'visible') {
          state.liveProgress.elapsedSeconds = (state.liveProgress.elapsedSeconds || 0) + 1;
          updateFloatingHud(state.liveProgress);
        }
      }, 1000);
    } else if (!active) {
      stopHudTick();
    }
  }

  function stopHudTick() {
    if (hudTickTimer) {
      clearInterval(hudTickTimer);
      hudTickTimer = null;
    }
  }

  document.getElementById('hud-toggle-min')?.addEventListener('click', () => {
    state.hudMinimized = !state.hudMinimized;
    const btn = document.getElementById('hud-toggle-min');
    if (btn) btn.textContent = state.hudMinimized ? '+' : '_';
    updateFloatingHud(state.liveProgress);
  });

  document.getElementById('hud-dismiss')?.addEventListener('click', () => {
    state.hudDismissed = true;
    updateFloatingHud(state.liveProgress);
  });

  document.getElementById('hud-open-console')?.addEventListener('click', () => switchTab('monitor'));

  document.getElementById('hud-stop-run')?.addEventListener('click', async () => {
    const tid = state.liveProgress?.taskId;
    if (!tid) return;
    try {
      await apiPost('/api/runner/stop', { taskId: tid });
      showToast('Stop signal sent');
      D.pollLiveProgress?.();
    } catch (e) {
      showToast(e.message);
    }
  });

  Object.assign(D, { updateFloatingHud });
})();
