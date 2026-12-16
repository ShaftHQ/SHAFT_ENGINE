(() => {
  const D = window.ShaftDash;
  const { state, apiGet, apiPost, esc, showToast, openModal, switchTab } = D;

  const expandedHistory = new Set();
  const preflightResults = new Map();

  function weatherForHealth(score) {
    if (score === undefined || score === null || score < 0) return { icon: '🌫️', label: 'No runs' };
    if (score >= 90) return { icon: '☀️', label: `${score}%` };
    if (score >= 60) return { icon: '⛅', label: `${score}%` };
    return { icon: '🌧️', label: `${score}%` };
  }

  function formatRelativeCountdown(iso) {
    if (!iso) return '—';
    const diffMs = new Date(iso).getTime() - Date.now();
    if (!Number.isFinite(diffMs)) return String(iso);
    if (diffMs <= 0) return 'Due now';
    const mins = Math.floor(diffMs / 60000);
    if (mins < 60) return `in ${mins}m`;
    const hrs = Math.floor(mins / 60);
    if (hrs < 24) return `in ${hrs}h ${mins % 60}m`;
    return `in ${Math.floor(hrs / 24)}d ${hrs % 24}h`;
  }

  function renderPipelines() {
    const data = state.schedules;
    const list = document.getElementById('pipelines-list');
    const kpi = document.getElementById('pipelines-summary-kpis');
    const warn = document.getElementById('pipelines-warning-banner');
    const maint = document.getElementById('bo-maintenance-banner');
    const queueBar = document.getElementById('pipelines-queue-bar');
    if (!list) return;

    const sum = data?.summary || {};
    if (warn) {
      warn.textContent = sum.storeWarning || '';
      warn.classList.toggle('hidden', !sum.storeWarning);
    }
    if (maint) maint.classList.toggle('hidden', !sum.schedulerPaused);

    const pauseBtn = document.getElementById('btn-pause-all-sched');
    if (pauseBtn) {
      pauseBtn.textContent = sum.schedulerPaused ? 'Resume Scheduler' : 'Pause All';
      pauseBtn.className = sum.schedulerPaused ? 'btn btn-primary btn-sm' : 'btn btn-secondary btn-sm';
    }

    if (kpi) {
      const nextCountdown = sum.nextRunAt ? formatRelativeCountdown(sum.nextRunAt) : '—';
      kpi.innerHTML = [
        ['Total Pipelines', sum.totalPipelines ?? 0],
        ['Enabled', sum.enabledPipelines ?? 0],
        ['Active / Queued', `${sum.activeRuns ?? 0} / ${sum.queuedCount ?? 0}`],
        ['Avg Health', (sum.avgHealthScore ?? -1) >= 0 ? `${sum.avgHealthScore}%` : '—'],
        ['Next Trigger', nextCountdown]
      ].map(([l, v]) => `<div class="kpi"><span class="kpi-label">${esc(l)}</span><strong class="kpi-val">${esc(v)}</strong></div>`).join('');
    }

    const queued = data?.queuedPipelines || [];
    if (queueBar) {
      queueBar.classList.toggle('hidden', queued.length === 0);
      queueBar.innerHTML = queued.length === 0 ? '' :
        `<strong>Queued (${queued.length}):</strong> ` +
        queued.map(q => `<span class="chip">#${q.position} ${esc(q.name)} (${esc(q.trigger)}) <button type="button" class="chip-x" data-dequeue="${esc(q.pipelineId)}">×</button></span>`).join('') +
        ' <button type="button" id="btn-clear-queue" class="btn btn-secondary btn-xs">Clear Queue</button>';
      queueBar.querySelectorAll('[data-dequeue]').forEach(b => b.addEventListener('click', () => dequeue(b.dataset.dequeue, false)));
      document.getElementById('btn-clear-queue')?.addEventListener('click', () => dequeue('', true));
    }

    const query = (document.getElementById('pipeline-search')?.value || '').trim().toLowerCase();
    const filter = document.getElementById('pipeline-filter')?.value || 'all';
    const platFilter = state.pipelinePlatformFilter || 'all';
    const pipes = (data?.pipelines || []).filter(p => {
      if (filter === 'enabled' && !p.enabled) return false;
      if (filter === 'paused' && p.enabled) return false;
      if (filter === 'failing' && (p.healthScore < 0 || p.healthScore >= 80)) return false;
      const plat = (p.runConfig?.targetPlatform || 'web').toLowerCase();
      if (platFilter !== 'all' && plat !== platFilter) return false;
      if (query && !JSON.stringify(p).toLowerCase().includes(query)) return false;
      return true;
    });

    if (pipes.length === 0) {
      list.innerHTML = '<div class="card muted">No pipelines match your filter. Click "+ New Pipeline" to create one.</div>';
    } else {
      list.innerHTML = pipes.map(p => renderSingleCard(p)).join('');
      wireCardActions(list, pipes);
    }
    renderActivityFeed(data?.recentActivity || []);
  }

  function renderStageGraph(stages) {
    return (stages || []).map((st, idx) => {
      const arrow = idx > 0 ? '<span class="stage-arrow" aria-hidden="true">→</span>' : '';
      return `${arrow}<div class="stage-node stage-${esc(st.status || 'pending')}"><span>${esc(st.name)}</span><small>${esc(st.status || 'pending')}</small></div>`;
    }).join('');
  }

  function renderPreflightDrawer(id) {
    const res = preflightResults.get(id);
    if (!res) return '';
    const checks = (res.checks || []).map(c => {
      const ok = c.ok !== false && c.passed !== false;
      return `<div class="preflight-row"><span class="badge ${ok ? 'badge-ok' : 'badge-warn'}">${ok ? 'OK' : 'WARN'}</span> <strong>${esc(c.name || c.id || 'Check')}</strong> <span class="muted">${esc(c.detail || c.message || '')}</span></div>`;
    }).join('');
    const targetInfo = res.resolvedTarget ? `<div class="muted" style="margin-bottom:6px;">Resolved target: <strong>${esc(res.resolvedTarget.effectiveTarget || res.resolvedTarget.target || 'local')}</strong> ${res.resolvedTarget.note ? '— ' + esc(res.resolvedTarget.note) : ''}</div>` : '';
    return `<div class="preflight-drawer" data-preflight-drawer="${esc(id)}">
      <div class="card-header" style="margin-bottom:6px;">
        <strong>Preflight Verification — ${res.ok === false ? 'Warnings Found' : 'Ready'}</strong>
        <button type="button" class="btn btn-secondary btn-xs" data-close-preflight="${esc(id)}">Dismiss</button>
      </div>
      ${targetInfo}
      ${checks || `<div class="muted">${esc(res.summary || 'All preflight checks passed.')}</div>`}
    </div>`;
  }

  function renderHistoryTable(p) {
    if (!expandedHistory.has(p.id)) return '';
    const history = [...(p.history || [])].reverse();
    if (history.length === 0) {
      return '<div class="muted" style="padding:8px 0;">No completed runs recorded for this pipeline yet.</div>';
    }
    const rows = history.slice(0, 10).map((h, i) => {
      const prev = history[i + 1];
      const status = String(h.status || 'unknown').toLowerCase();
      const badgeCls = status === 'passed' ? 'badge-ok' : (status === 'stopped' ? 'badge-warn' : 'badge-bad');
      const passRate = h.totalTests > 0 ? `${Math.round(((h.passed || 0) * 100) / h.totalTests)}%` : '—';
      const canDiff = Boolean(h.archiveId && prev?.archiveId);
      const diffBtn = canDiff
        ? `<button type="button" class="btn btn-secondary btn-xs" data-diff-base="${esc(prev.archiveId)}" data-diff-head="${esc(h.archiveId)}">Diff vs Prev</button>`
        : '<span class="muted">—</span>';
      return `<tr>
        <td>#${esc(h.runNumber ?? (history.length - i))}</td>
        <td><span class="badge ${badgeCls}">${esc(status)}</span></td>
        <td>${esc(h.finishedAt || h.startedAt || '—')}</td>
        <td>${esc(passRate)} (${esc(h.passed ?? 0)}/${esc(h.totalTests ?? 0)})</td>
        <td>${esc(D.formatElapsed(h.durationMs || 0))}</td>
        <td><code>${esc(h.archiveId || '—')}</code></td>
        <td>${diffBtn}</td>
      </tr>`;
    }).join('');
    return `<div class="table-wrap" style="margin-top:10px;">
      <table class="data-table">
        <thead><tr><th>Run</th><th>Status</th><th>Finished</th><th>Pass Rate</th><th>Duration</th><th>Archive</th><th>Diff</th></tr></thead>
        <tbody>${rows}</tbody>
      </table>
    </div>`;
  }

  function renderSingleCard(p) {
    const rc = p.runConfig || {};
    const weather = weatherForHealth(p.healthScore);
    const live = p.currentlyRunning ? (state.liveProgress || {}) : null;
    const liveStrip = p.currentlyRunning ? `<div class="bo-live-strip">
      <span>▶ Running <code>${esc(p.activeTaskId || '')}</code> · Seen ${esc(live?.seen ?? 0)} · Passed ${esc(live?.passed ?? 0)} · Failed ${esc(live?.failed ?? 0)}</span>
      <button type="button" class="btn btn-danger btn-xs" data-stop-live="${esc(p.id)}" data-task-id="${esc(p.activeTaskId || '')}">Stop</button>
    </div>` : '';
    const statusBadge = p.currentlyRunning
      ? '<span class="badge badge-info">RUNNING</span>'
      : (p.queued ? `<span class="badge badge-warn">QUEUED #${p.queuePosition}</span>`
        : (p.enabled ? '<span class="badge badge-ok">ENABLED</span>' : '<span class="badge badge-muted">PAUSED</span>'));
    const nextCountdown = p.nextRunAt ? `${p.nextRunAt} (${formatRelativeCountdown(p.nextRunAt)})` : 'Paused';
    const histOpen = expandedHistory.has(p.id);
    const histCount = (p.history || []).length;

    return `<div class="pipeline-card">
      <div class="pipeline-head">
        <div>
          <h3><span title="Health ${esc(weather.label)}">${weather.icon}</span> ${esc(p.name)} ${statusBadge}</h3>
          <div class="muted">${esc(p.description || '')} · <code>${esc(p.effectiveCron || '')}</code> · Next: <strong class="next-run-countdown" data-next-iso="${esc(p.nextRunAt || '')}">${esc(nextCountdown)}</strong></div>
        </div>
        <div class="btn-group">
          <button type="button" class="btn btn-primary btn-xs" data-p-act="run" data-p-id="${esc(p.id)}">Run Now</button>
          <button type="button" class="btn btn-secondary btn-xs" data-p-act="preflight" data-p-id="${esc(p.id)}">Preflight</button>
          <button type="button" class="btn btn-secondary btn-xs" data-p-act="toggle" data-p-id="${esc(p.id)}" data-p-enabled="${!p.enabled}">${p.enabled ? 'Pause' : 'Enable'}</button>
          <button type="button" class="btn btn-secondary btn-xs" data-p-act="edit" data-p-id="${esc(p.id)}">Edit</button>
          <button type="button" class="btn btn-secondary btn-xs" data-p-act="clone" data-p-id="${esc(p.id)}">Clone</button>
          <button type="button" class="btn btn-secondary btn-xs" data-p-act="history" data-p-id="${esc(p.id)}">${histOpen ? 'Hide' : 'History'} (${histCount})</button>
          <button type="button" class="btn btn-secondary btn-xs" data-p-act="digest" data-p-id="${esc(p.id)}">Digest</button>
          <button type="button" class="btn btn-secondary btn-xs" data-p-act="ci" data-p-id="${esc(p.id)}">Export CI</button>
          <button type="button" class="btn btn-secondary btn-xs" data-p-act="os" data-p-id="${esc(p.id)}">OS Export</button>
          <button type="button" class="btn btn-secondary btn-xs" data-p-act="clear" data-p-id="${esc(p.id)}">Clear Hist</button>
          <button type="button" class="btn btn-danger btn-xs" data-p-act="delete" data-p-id="${esc(p.id)}">Delete</button>
        </div>
      </div>
      ${liveStrip}
      <div class="stage-graph">${renderStageGraph(p.stages)}</div>
      ${renderPreflightDrawer(p.id)}
      <div class="pipeline-meta muted">
        <span>Platform: <strong>${esc(rc.targetPlatform || 'web')}</strong></span>
        <span>Target: <strong>${esc(rc.target || 'local')}</strong></span>
        <span>Scope: <strong>${esc(rc.testScope || 'all')}</strong> ${rc.scopeId ? `(${esc(rc.scopeId)})` : ''}</span>
        <span>Health: <strong>${p.healthScore >= 0 ? p.healthScore + '%' : '—'}</strong></span>
        <span>Runs: <strong>${p.runCounter ?? 0}</strong></span>
      </div>
      ${renderHistoryTable(p)}
    </div>`;
  }

  function renderActivityFeed(items) {
    const el = document.getElementById('bo-activity-feed');
    if (!el) return;
    if (!items || items.length === 0) {
      el.innerHTML = '<div class="card-header"><div><h3>Recent Pipeline Activity</h3><p class="muted">No scheduled runs recorded yet.</p></div></div>';
      return;
    }
    const rows = items.slice(0, 12).map(a => {
      const st = String(a.status || 'unknown').toLowerCase();
      const cls = st === 'passed' ? 'badge-ok' : (st === 'stopped' ? 'badge-warn' : 'badge-bad');
      return `<tr>
        <td><span class="badge ${cls}">${esc(st)}</span></td>
        <td><strong>${esc(a.pipelineName || a.pipelineId || '')}</strong></td>
        <td>${esc(a.targetPlatform || 'web')} · ${esc(a.testScope || 'all')}</td>
        <td>${esc(a.trigger || 'manual')}</td>
        <td>${esc(a.finishedAt || a.startedAt || '—')}</td>
        <td>${esc(D.formatElapsed(a.durationMs || 0))}</td>
      </tr>`;
    }).join('');
    el.innerHTML = `<div class="card-header"><div><h3>Recent Pipeline Activity</h3><p class="muted">Latest runs across scheduled pipelines</p></div></div>
      <div class="table-wrap"><table class="data-table"><thead><tr><th>Status</th><th>Pipeline</th><th>Target</th><th>Trigger</th><th>Time</th><th>Duration</th></tr></thead><tbody>${rows}</tbody></table></div>`;
  }

  function wireCardActions(container, pipes) {
    container.querySelectorAll('[data-p-act]').forEach(btn => {
      btn.addEventListener('click', () => handleCardAction(btn, pipes));
    });
    container.querySelectorAll('[data-close-preflight]').forEach(btn => {
      btn.addEventListener('click', () => {
        preflightResults.delete(btn.dataset.closePreflight);
        renderPipelines();
      });
    });
    container.querySelectorAll('[data-stop-live]').forEach(btn => {
      btn.addEventListener('click', async () => {
        try {
          await apiPost('/api/runner/stop', { taskId: btn.dataset.taskId || state.liveProgress?.taskId || '' });
          showToast('Stop signal sent.');
          await refreshSchedules();
        } catch (e) {
          showToast('Stop failed: ' + e.message);
        }
      });
    });
    container.querySelectorAll('[data-diff-base]').forEach(btn => {
      btn.addEventListener('click', () => {
        const baseSel = document.getElementById('diff-base-select');
        const headSel = document.getElementById('diff-head-select');
        if (baseSel) baseSel.value = btn.dataset.diffBase;
        if (headSel) headSel.value = btn.dataset.diffHead;
        switchTab('monitor');
        document.getElementById('btn-run-diff')?.click();
      });
    });
  }

  async function handleCardAction(btn, pipes) {
    const act = btn.dataset.pAct;
    const id = btn.dataset.pId;
    try {
      if (act === 'run') {
        const res = await apiPost('/api/schedules/trigger', { id });
        showToast(res.queued ? `Queued pipeline #${res.queuePosition}` : `Started pipeline (${res.taskId || 'running'})`);
        if (!res.queued) switchTab('monitor');
      } else if (act === 'preflight') {
        const res = await apiPost('/api/schedules/preflight', { id });
        preflightResults.set(id, res);
        renderPipelines();
      } else if (act === 'toggle') {
        await apiPost('/api/schedules/toggle', { id, enabled: btn.dataset.pEnabled === 'true' });
        await refreshSchedules();
      } else if (act === 'edit') {
        const p = pipes.find(x => x.id === id);
        if (p) D.openEditor?.(p);
      } else if (act === 'clone') {
        await apiPost('/api/schedules/clone', { id });
        await refreshSchedules();
      } else if (act === 'history') {
        if (expandedHistory.has(id)) expandedHistory.delete(id);
        else expandedHistory.add(id);
        renderPipelines();
      } else if (act === 'digest') {
        const res = await apiGet(`/api/schedules/digest?id=${encodeURIComponent(id)}`);
        openModal('Run Digest', `<pre class="code-box">${esc(res.digest || JSON.stringify(res, null, 2))}</pre>`);
      } else if (act === 'ci') {
        await openCiExportModal(id, 'github-actions');
      } else if (act === 'os') {
        const res = await apiGet(`/api/schedules/export-os?id=${encodeURIComponent(id)}`);
        openModal('OS Scheduler Export',
          `<div class="muted" style="margin-bottom:8px;">Copy into cron (Linux), launchd plist (macOS), or Task Scheduler (Windows)</div>` +
          ['cron', 'launchd', 'windows'].map(k =>
            `<h4>${esc(k.toUpperCase())}</h4><pre class="code-box">${esc(res[k] || '')}</pre>`
          ).join(''));
      } else if (act === 'clear') {
        await apiPost('/api/schedules/clear-history', { id });
        await refreshSchedules();
      } else if (act === 'delete') {
        await handleDeleteClick(btn, id);
      }
    } catch (e) {
      showToast('Pipeline action failed: ' + e.message);
    }
  }

  async function handleDeleteClick(btn, id) {
    if (btn.dataset.confirmDelete !== 'true') {
      btn.dataset.confirmDelete = 'true';
      btn.textContent = 'Confirm Delete?';
      setTimeout(() => {
        if (btn.dataset.confirmDelete === 'true') {
          btn.dataset.confirmDelete = 'false';
          btn.textContent = 'Delete';
        }
      }, 5000);
      return;
    }
    await apiPost('/api/schedules/delete', { id });
    await refreshSchedules();
  }

  async function openCiExportModal(pipelineId, initialProvider) {
    const provider = initialProvider || 'github-actions';
    try {
      const res = await apiGet(`/api/schedules/export-ci?id=${encodeURIComponent(pipelineId)}&provider=${encodeURIComponent(provider)}`);
      const providers = ['github-actions', 'gitlab-ci', 'azure-pipelines', 'jenkins'];
      const tabs = providers.map(pr =>
        `<button type="button" class="btn btn-xs ${pr === provider ? 'btn-primary' : 'btn-secondary'}" data-ci-prov="${pr}">${pr}</button>`
      ).join('');
      openModal(`Export CI Pipeline — ${res.filename || ''}`,
        `<div class="btn-group modal-tabs">${tabs}</div>
         <p class="muted">Save as <code>${esc(res.filename || '')}</code></p>
         <pre id="ci-yaml-pre" class="code-box">${esc(res.content || '')}</pre>
         <div class="right-actions" style="margin-top:8px;">
           <button type="button" id="btn-copy-ci-yaml" class="btn btn-primary btn-sm">Copy YAML</button>
           <button type="button" id="btn-download-ci-yaml" class="btn btn-secondary btn-sm">Download File</button>
         </div>`);
      document.querySelectorAll('[data-ci-prov]').forEach(b => {
        b.addEventListener('click', () => openCiExportModal(pipelineId, b.dataset.ciProv));
      });
      document.getElementById('btn-copy-ci-yaml')?.addEventListener('click', () => D.copyText(res.content || '', 'CI YAML copied.'));
      document.getElementById('btn-download-ci-yaml')?.addEventListener('click', () => {
        const blob = new Blob([res.content || ''], { type: 'text/plain' });
        const a = document.createElement('a');
        a.href = URL.createObjectURL(blob);
        a.download = res.filename || 'pipeline.yml';
        a.click();
      });
    } catch (e) {
      showToast('CI export failed: ' + e.message);
    }
  }

  async function refreshSchedules() {
    state.schedules = await apiGet('/api/schedules');
    renderPipelines();
  }

  async function dequeue(id, clearAll) {
    await apiPost('/api/schedules/dequeue', { id, clearAll });
    await refreshSchedules();
  }

  document.getElementById('pipeline-search')?.addEventListener('input', renderPipelines);
  document.getElementById('pipeline-filter')?.addEventListener('change', renderPipelines);
  document.querySelectorAll('#pipeline-platform-pills .filter-pill[data-pipe-plat]').forEach(btn => {
    btn.addEventListener('click', () => {
      document.querySelectorAll('#pipeline-platform-pills .filter-pill').forEach(b => b.classList.remove('active'));
      btn.classList.add('active');
      state.pipelinePlatformFilter = btn.dataset.pipePlat || 'all';
      renderPipelines();
    });
  });

  document.getElementById('btn-pause-all-sched')?.addEventListener('click', async () => {
    const paused = !state.schedules?.summary?.schedulerPaused;
    await apiPost('/api/schedules/scheduler-state', { paused });
    await refreshSchedules();
    showToast(paused ? 'Scheduler maintenance mode enabled.' : 'Scheduler resumed.');
  });

  document.getElementById('btn-export-bundle')?.addEventListener('click', async () => {
    try {
      const bundle = await apiGet('/api/schedules/export-bundle');
      const blob = new Blob([JSON.stringify(bundle, null, 2)], { type: 'application/json' });
      const a = document.createElement('a');
      a.href = URL.createObjectURL(blob);
      a.download = 'shaft-pipelines-bundle.json';
      a.click();
    } catch (e) {
      showToast('Export failed: ' + e.message);
    }
  });

  document.getElementById('btn-import-bundle')?.addEventListener('click', () => document.getElementById('import-bundle-file')?.click());
  document.getElementById('import-bundle-file')?.addEventListener('change', async e => {
    const file = e.target.files?.[0];
    if (!file) return;
    try {
      const json = JSON.parse(await file.text());
      const res = await apiPost('/api/schedules/import', json);
      showToast(`Imported ${res.importedCount ?? 0} pipelines.`);
      await refreshSchedules();
    } catch (err) {
      showToast('Import failed: ' + err.message);
    }
    e.target.value = '';
  });

  setInterval(() => {
    document.querySelectorAll('.next-run-countdown[data-next-iso]').forEach(el => {
      const iso = el.dataset.nextIso;
      if (iso) el.textContent = `${iso} (${formatRelativeCountdown(iso)})`;
    });
  }, 15000);

  Object.assign(D, { renderPipelines, refreshSchedules });
})();
