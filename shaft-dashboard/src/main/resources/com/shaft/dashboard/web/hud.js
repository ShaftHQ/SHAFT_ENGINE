(() => {
  const D = window.ShaftDash;
  const { state, apiPost, esc, formatElapsed, showToast, switchTab } = D;

  let hudTickTimer = null;

  function updateFloatingHud(lp, lines) {
    const hud = document.getElementById('floating-run-hud');
    const headerBtn = document.getElementById('btn-open-progress-win');
    if (headerBtn) {
      const hasAny = Boolean(lp && lp.hasRun);
      headerBtn.classList.toggle('hidden', !hasAny);
      if (hasAny) {
        headerBtn.textContent = lp.active
          ? `Running (${formatElapsed(lp.elapsedSeconds)})`
          : `Last Run: ${lp.status || 'done'}`;
      }
    }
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
    const track = document.getElementById('hud-progress-track');
    const metrics = document.getElementById('hud-metrics');
    const phase = document.getElementById('hud-phase');
    const logTail = document.getElementById('hud-log-tail');
    const stopBtn = document.getElementById('hud-stop-run');

    const active = Boolean(lp.active);
    dot?.classList.toggle('active', active);
    track?.classList.toggle('hidden', !active);
    if (title) title.textContent = lp.taskName || 'Test Run';
    if (badge) {
      badge.textContent = lp.status || (active ? 'running' : 'done');
      badge.className = 'badge ' + (active ? 'badge-info' : (lp.status === 'succeeded' ? 'badge-ok' : 'badge-err'));
    }
    if (stopBtn) stopBtn.classList.toggle('hidden', !active);
    if (metrics) {
      metrics.innerHTML = `<div class="hud-kpi-grid">
        <div><span>Elapsed</span><strong>${esc(formatElapsed(lp.elapsedSeconds))}</strong></div>
        <div><span>Seen</span><strong>${esc(lp.testsSeen || 0)}</strong></div>
        <div><span>Passed</span><strong>${esc(lp.passed || 0)}</strong></div>
        <div><span>Failed</span><strong>${esc(lp.failed || 0)}</strong></div>
      </div>`;
    }
    if (phase) {
      const batch = lp.batchMode ? `Batch ${lp.batchIndex}/${lp.batchTotal} · ` : '';
      const target = lp.targetPlatform ? `${lp.targetPlatform.toUpperCase()} / ${(lp.target || 'local').toUpperCase()} · ` : '';
      phase.textContent = `${batch}${target}${active ? 'Executing live...' : `Finished (${lp.status || 'done'})`}`;
    }
    if (logTail) {
      const tailSource = Array.isArray(lines) ? lines : (state.logLines || []);
      const tail = tailSource.slice(-60);
      logTail.classList.toggle('hidden', tail.length === 0 || Boolean(state.hudMinimized));
      if (tail.length > 0) {
        logTail.textContent = tail.join('\n');
        logTail.scrollTop = logTail.scrollHeight;
      }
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

  document.getElementById('btn-open-progress-win')?.addEventListener('click', () => {
    state.hudDismissed = false;
    state.hudMinimized = false;
    updateFloatingHud(state.liveProgress, state.logLines);
  });

  document.getElementById('hud-toggle-min')?.addEventListener('click', () => {
    state.hudMinimized = !state.hudMinimized;
    const btn = document.getElementById('hud-toggle-min');
    if (btn) btn.textContent = state.hudMinimized ? '+' : '_';
    updateFloatingHud(state.liveProgress, state.logLines);
  });

  document.getElementById('hud-dismiss')?.addEventListener('click', () => {
    state.hudDismissed = true;
    updateFloatingHud(state.liveProgress, state.logLines);
  });

  document.getElementById('hud-open-console')?.addEventListener('click', () => switchTab('monitor'));

  document.getElementById('hud-build-allure')?.addEventListener('click', async () => {
    const btn = document.getElementById('hud-build-allure');
    D.setButtonBusy?.(btn, true, 'Allure...');
    try {
      const res = await apiPost('/api/results/allure-build', {});
      showToast(res.message || 'Allure report generated');
    } catch (e) {
      showToast(e.message);
    } finally {
      D.setButtonBusy?.(btn, false);
    }
  });

  document.getElementById('hud-email-report')?.addEventListener('click', () => {
    switchTab('monitor');
    document.getElementById('btn-open-email-modal')?.click();
  });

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
