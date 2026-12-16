(() => {
  const D = window.ShaftDash;
  const { state, apiGet, apiPost, esc, showToast, openModal, switchTab } = D;

  function renderPipelines() {
    const data = state.schedules || { summary: {}, pipelines: [], queuedPipelines: [] };
    const sum = data.summary || {};
    const pipes = data.pipelines || [];
    const queue = data.queuedPipelines || [];

    const navBadge = document.getElementById('nav-pipelines-badge');
    if (navBadge) {
      navBadge.textContent = String(sum.enabledPipelines || 0);
      navBadge.classList.toggle('hidden', !sum.enabledPipelines);
    }

    const pauseBtn = document.getElementById('btn-pause-all-sched');
    if (pauseBtn) {
      pauseBtn.textContent = sum.schedulerPaused ? 'Resume All' : 'Pause All';
    }

    const warnBanner = document.getElementById('pipelines-warning-banner');
    if (warnBanner) {
      warnBanner.classList.toggle('hidden', !sum.storeWarning);
      warnBanner.textContent = sum.storeWarning || '';
    }

    document.getElementById('pipelines-summary-kpis').innerHTML = `
      <div class="kpi-card"><div class="kpi-label">Configured Pipelines</div><div class="kpi-value">${sum.totalPipelines || 0}</div><div class="kpi-sub">${sum.enabledPipelines || 0} enabled</div></div>
      <div class="kpi-card"><div class="kpi-label">Active / Queued</div><div class="kpi-value">${sum.activeRuns || 0} / ${sum.queuedCount || 0}</div><div class="kpi-sub">${sum.schedulerPaused ? 'Maintenance Paused' : 'Scheduler Running'}</div></div>
      <div class="kpi-card"><div class="kpi-label">Avg Health</div><div class="kpi-value">${sum.avgHealthScore >= 0 ? sum.avgHealthScore + '%' : 'N/A'}</div><div class="kpi-sub">${sum.totalRecordedRuns || 0} recorded run(s)</div></div>
      <div class="kpi-card"><div class="kpi-label">Timezone</div><div class="kpi-value">${esc(sum.timezone || 'UTC')}</div><div class="kpi-sub">${sum.nextRunAt ? 'Next: ' + esc(sum.nextRunAt) : 'No upcoming run'}</div></div>
    `;

    const qBar = document.getElementById('pipelines-queue-bar');
    qBar.classList.toggle('hidden', queue.length === 0);
    if (queue.length > 0) {
      qBar.innerHTML = `<strong>FIFO Queue (${queue.length}):</strong> `
        + queue.map(q => `<span class="badge badge-warn">#${q.position} ${esc(q.name)} <button class="btn btn-secondary btn-xs" data-deq="${esc(q.pipelineId)}">×</button></span>`).join('')
        + `<button id="btn-clear-queue" class="btn btn-secondary btn-xs">Clear Queue</button>`;
      qBar.querySelectorAll('[data-deq]').forEach(b => b.addEventListener('click', () => dequeue(b.dataset.deq, false)));
      document.getElementById('btn-clear-queue')?.addEventListener('click', () => dequeue('', true));
    }

    renderPipelineCards(pipes);
  }

  function renderPipelineCards(pipes) {
    const q = (document.getElementById('pipeline-search')?.value || '').trim().toLowerCase();
    const filt = document.getElementById('pipeline-filter')?.value || 'all';
    const visible = pipes.filter(p => {
      if (q && !(p.name || '').toLowerCase().includes(q) && !(p.id || '').toLowerCase().includes(q)) return false;
      if (filt === 'enabled' && !p.enabled) return false;
      if (filt === 'paused' && p.enabled) return false;
      if (filt === 'failing' && !(p.healthScore >= 0 && p.healthScore < 80)) return false;
      return true;
    });

    const container = document.getElementById('pipelines-list');
    container.innerHTML = visible.map(p => renderSingleCard(p)).join('')
      || '<div class="card muted">No scheduled pipelines match the current filter. Click "+ New Pipeline" to create one.</div>';

    wireCardActions(container, pipes);
  }

  function renderSingleCard(p) {
    const health = p.healthScore < 0 ? 'New' : `${p.healthScore}%`;
    const healthCls = p.healthScore < 0 ? 'badge-info' : (p.healthScore >= 80 ? 'badge-ok' : (p.healthScore >= 50 ? 'badge-warn' : 'badge-err'));
    const lastHist = (p.history || [])[0];
    const stages = lastHist?.stages || [
      { name: 'Suite & Preflight', status: 'pending', durationSec: 0 },
      { name: 'Execute Tests', status: 'pending', durationSec: 0 },
      { name: 'Classify & Archive', status: 'pending', durationSec: 0 },
      { name: 'Allure Report', status: 'pending', durationSec: 0 }
    ];
    const stagesHtml = stages.map((st, idx) =>
      `<button type="button" class="stage-node ${esc(st.status)}" data-stage-pid="${esc(p.id)}" data-stage-idx="${idx}">${esc(st.name)} · ${st.durationSec || 0}s</button>`
    ).join('');

    return `<div class="pipeline-card">
      <div class="pipeline-head">
        <div>
          <strong>${esc(p.name)}</strong> <code>${esc(p.id)}</code>
          <span class="badge ${p.enabled ? 'badge-ok' : 'badge-warn'}">${p.enabled ? 'Enabled' : 'Paused'}</span>
          <span class="badge ${healthCls}">Health: ${health}</span>
          ${p.currentlyRunning ? '<span class="badge badge-info">Running</span>' : ''}
          ${p.queued ? `<span class="badge badge-warn">Queued #${p.queuePosition}</span>` : ''}
          <div class="muted">${esc(p.scheduleDescription || p.effectiveCron)} · <code>${esc(p.effectiveCron)}</code> · ${esc(p.runConfig?.targetPlatform || 'web')} (${esc(p.runConfig?.testScope || 'all')})</div>
        </div>
        <div class="btn-group">
          <button class="btn btn-primary btn-xs" data-p-act="trigger" data-p-id="${esc(p.id)}">Run Now</button>
          <button class="btn btn-secondary btn-xs" data-p-act="preflight" data-p-id="${esc(p.id)}">Dry-Run</button>
          <button class="btn btn-secondary btn-xs" data-p-act="toggle" data-p-id="${esc(p.id)}" data-p-enabled="${!p.enabled}">${p.enabled ? 'Pause' : 'Resume'}</button>
          <button class="btn btn-secondary btn-xs" data-p-act="edit" data-p-id="${esc(p.id)}">Edit</button>
          <button class="btn btn-secondary btn-xs" data-p-act="clone" data-p-id="${esc(p.id)}">Clone</button>
          <button class="btn btn-secondary btn-xs" data-p-act="digest" data-p-id="${esc(p.id)}">Digest</button>
          <button class="btn btn-secondary btn-xs" data-p-act="ci" data-p-id="${esc(p.id)}">Export CI</button>
          <button class="btn btn-secondary btn-xs" data-p-act="os" data-p-id="${esc(p.id)}">OS Cron</button>
          <button class="btn btn-secondary btn-xs" data-p-act="clear" data-p-id="${esc(p.id)}">Clear History</button>
          <button class="btn btn-danger btn-xs" data-p-act="delete" data-p-id="${esc(p.id)}">Delete</button>
        </div>
      </div>
      <div class="stages-row">${stagesHtml}</div>
      <div id="stage-drawer-${esc(p.id)}" class="info-banner hidden"></div>
      <div class="muted">Recent runs: ${(p.history || []).slice(0, 5).map(h =>
        `#${esc(h.runNumber)} ${esc(h.status)} (${h.summary?.passed || 0}/${h.summary?.total || 0})${h.archiveFolder ? ` [<a href="#" data-open-arch="${esc(h.archiveFolder)}">archive</a>]` : ''}`
      ).join(' · ') || 'No runs yet'}</div>
    </div>`;
  }

  function wireCardActions(container, pipes) {
    container.querySelectorAll('[data-stage-pid]').forEach(btn => {
      btn.addEventListener('click', () => {
        const pipe = pipes.find(x => x.id === btn.dataset.stagePid);
        const last = (pipe?.history || [])[0];
        const st = last?.stages?.[Number(btn.dataset.stageIdx)];
        const drawer = document.getElementById(`stage-drawer-${btn.dataset.stagePid}`);
        if (!drawer || !st) return;
        drawer.classList.remove('hidden');
        drawer.textContent = `Stage "${st.name}": status=${st.status}, duration=${st.durationSec || 0}s${last?.archiveFolder ? ', archive=' + last.archiveFolder : ''}`;
      });
    });

    container.querySelectorAll('[data-open-arch]').forEach(a => {
      a.addEventListener('click', ev => {
        ev.preventDefault();
        D.selectArchiveAndOpen?.(a.dataset.openArch);
        switchTab('monitor');
      });
    });

    container.querySelectorAll('[data-p-act]').forEach(btn => {
      btn.addEventListener('click', () => handleCardAction(btn, pipes));
    });
  }

  async function handleCardAction(btn, pipes) {
    const act = btn.dataset.pAct;
    const id = btn.dataset.pId;
    try {
      if (act === 'trigger') {
        const res = await apiPost('/api/schedules/trigger', { id });
        state.hudDismissed = false;
        showToast(res.message || 'Triggered');
        if (!res.queued) switchTab('monitor');
      } else if (act === 'preflight') {
        const res = await apiPost('/api/schedules/preflight', { id });
        openModal(`Preflight: ${res.name}`, `<pre class="code-box">${esc(JSON.stringify(res, null, 2))}</pre>`);
      } else if (act === 'toggle') {
        await apiPost('/api/schedules/toggle', { id, enabled: btn.dataset.pEnabled === 'true' });
        showToast('Updated schedule state');
      } else if (act === 'edit') {
        const p = pipes.find(x => x.id === id);
        if (p) openEditor(p);
      } else if (act === 'clone') {
        await apiPost('/api/schedules/clone', { id });
        showToast('Pipeline cloned (paused)');
      } else if (act === 'digest') {
        const res = await apiGet(`/api/schedules/digest?id=${encodeURIComponent(id)}`);
        openModal(`Digest: ${id}`, `<pre class="code-box">${esc(res.content || '')}</pre>`);
      } else if (act === 'ci') {
        await openCiExportModal(id, 'github');
      } else if (act === 'os') {
        const res = await apiGet(`/api/schedules/export-os?id=${encodeURIComponent(id)}`);
        openModal(`OS Scheduler Export: ${res.name}`, `
          <h4>CLI</h4><pre class="code-box">${esc(res.cliRunScheduleCmd)}</pre>
          <h4>Linux / macOS Crontab</h4><pre class="code-box">${esc(res.unixCrontabLine)}</pre>
          <h4>Linux systemd --user</h4><pre class="code-box">${esc(res.systemdUserUnit)}</pre>
          <h4>macOS launchd Plist</h4><pre class="code-box">${esc(res.macLaunchdPlist)}</pre>
          <h4>Windows Task Scheduler (schtasks)</h4><pre class="code-box">${esc(res.windowsSchtasksCmd)}</pre>
        `);
      } else if (act === 'clear') {
        await apiPost('/api/schedules/clear-history', { id });
        showToast('History cleared');
      } else if (act === 'delete') {
        if (btn.dataset.confirm !== '1') {
          btn.dataset.confirm = '1';
          btn.textContent = 'Confirm Delete?';
          return;
        }
        await apiPost('/api/schedules/delete', { id });
        showToast('Pipeline deleted');
      }
      await refreshSchedules();
    } catch (e) { showToast(e.message); }
  }

  async function openCiExportModal(pipelineId, initialProvider) {
    const providers = [
      { id: 'github', label: 'GitHub Actions' },
      { id: 'azure', label: 'Azure DevOps' },
      { id: 'gitlab', label: 'GitLab CI' },
      { id: 'jenkins', label: 'Jenkinsfile' }
    ];
    const renderProvider = async provider => {
      const res = await apiGet(`/api/schedules/export-ci?id=${encodeURIComponent(pipelineId)}&provider=${encodeURIComponent(provider)}`);
      const tabsHtml = providers.map(p =>
        `<button type="button" class="btn btn-secondary btn-xs ${p.id === provider ? 'active' : ''}" data-ci-prov="${p.id}">${p.label}</button>`
      ).join('');
      const notesHtml = (res.syntaxNotes || []).map(n => `<li>${esc(n)}</li>`).join('');
      openModal(`Export CI Workflow: ${pipelineId}`, `
        <div class="btn-group modal-tabs" style="margin-bottom:10px;">${tabsHtml}</div>
        <div class="info-banner">File: <code>${esc(res.fileName)}</code> · Zero literal secrets: <strong>${res.zeroLiteralSecrets ? 'Verified' : 'Checked'}</strong></div>
        <ul class="muted" style="margin:6px 0 10px 18px;">${notesHtml}</ul>
        <pre id="ci-export-code" class="code-box">${esc(res.content || '')}</pre>
        <div class="right-actions" style="margin-top:10px;">
          <button type="button" id="btn-ci-copy" class="btn btn-secondary btn-sm">Copy Workflow</button>
          <button type="button" id="btn-ci-download" class="btn btn-primary btn-sm">Download File</button>
        </div>
      `);
      document.querySelectorAll('[data-ci-prov]').forEach(b => {
        b.addEventListener('click', () => renderProvider(b.dataset.ciProv).catch(e => showToast(e.message)));
      });
      document.getElementById('btn-ci-copy')?.addEventListener('click', () => D.copyText?.(res.content || '', 'CI workflow copied'));
      document.getElementById('btn-ci-download')?.addEventListener('click', () => {
        const blob = new Blob([res.content || ''], { type: 'text/plain;charset=utf-8' });
        const a = document.createElement('a');
        a.href = URL.createObjectURL(blob);
        a.download = (res.fileName || 'pipeline.yml').split('/').pop();
        a.click();
        URL.revokeObjectURL(a.href);
      });
    };
    await renderProvider(initialProvider || 'github');
  }

  async function refreshSchedules() {
    state.schedules = await apiGet('/api/schedules');
    renderPipelines();
  }

  async function dequeue(id, clearAll) {
    await apiPost('/api/schedules/dequeue', { id, clearAll });
    await refreshSchedules();
  }

  let editingRunConfig = {};

  function openEditor(existing) {
    const card = document.getElementById('pipeline-editor-card');
    card.classList.remove('hidden');
    document.getElementById('editor-title').textContent = existing ? `Edit Pipeline: ${existing.name}` : 'Create Scheduled Pipeline';
    document.getElementById('ed-id').value = existing?.id || '';
    document.getElementById('ed-name').value = existing?.name || '';
    document.getElementById('ed-desc').value = existing?.description || '';
    document.getElementById('ed-mode').value = existing?.scheduleType || 'nightly';
    document.getElementById('ed-time').value = existing?.timeOfDay || '02:00';
    document.getElementById('ed-interval').value = existing?.intervalMinutes || 360;
    document.getElementById('ed-cron').value = existing?.cronExpression || '0 2 * * *';
    document.getElementById('ed-prune').value = existing?.autoPruneKeep ?? 10;
    document.getElementById('ed-enabled').checked = existing?.enabled ?? true;
    document.getElementById('ed-auto-allure').checked = existing?.autoAllure ?? true;

    const rc = existing?.runConfig || {};
    editingRunConfig = { ...rc, headless: true, runType: 'nightly' };
    document.getElementById('ed-platform').value = rc.targetPlatform || 'web';
    document.getElementById('ed-scope').value = rc.testScope || 'all';
    document.getElementById('ed-scope-id').value = rc.scopeId || rc.customClass || '';
    const days = existing?.daysOfWeek || ['SUN'];
    document.querySelectorAll('input[name="ed-day"]').forEach(cb => { cb.checked = days.includes(cb.value); });
    syncEditorModeFields();
    previewEditorCron();
  }

  function openPipelineEditorFromRunner(cfg) {
    openEditor({
      name: `Scheduled ${cfg.testScope || 'all'} (${cfg.targetPlatform || 'web'})`,
      scheduleType: 'nightly',
      timeOfDay: '02:00',
      autoAllure: true,
      autoPruneKeep: 10,
      runConfig: { ...cfg, headless: true, runType: 'nightly' }
    });
  }

  function syncEditorModeFields() {
    const mode = document.getElementById('ed-mode').value;
    document.getElementById('ed-time-wrap').classList.toggle('hidden', mode === 'interval' || mode === 'cron');
    document.getElementById('ed-interval-wrap').classList.toggle('hidden', mode !== 'interval');
    document.getElementById('ed-cron-wrap').classList.toggle('hidden', mode !== 'cron');
    document.getElementById('ed-days-wrap').classList.toggle('hidden', mode !== 'weekly');
  }

  async function previewEditorCron() {
    const days = [...document.querySelectorAll('input[name="ed-day"]:checked')].map(c => c.value);
    try {
      const res = await apiPost('/api/schedules/preview', {
        scheduleType: document.getElementById('ed-mode').value,
        timeOfDay: document.getElementById('ed-time').value,
        intervalMinutes: Number(document.getElementById('ed-interval').value),
        cronExpression: document.getElementById('ed-cron').value,
        daysOfWeek: days
      });
      document.getElementById('ed-cron-preview').textContent =
        `${res.scheduleDescription} (${res.effectiveCron}) · Next: ${(res.nextRuns || []).slice(0, 3).join(' | ')}`;
    } catch (e) {
      document.getElementById('ed-cron-preview').textContent = 'Invalid schedule: ' + e.message;
    }
  }

  document.getElementById('btn-new-pipeline')?.addEventListener('click', () => openEditor(null));
  document.getElementById('btn-close-editor')?.addEventListener('click', () => document.getElementById('pipeline-editor-card').classList.add('hidden'));
  document.getElementById('btn-import-from-runner')?.addEventListener('click', () => {
    const cfg = D.collectRunPayload?.();
    if (cfg) openPipelineEditorFromRunner(cfg);
  });
  ['ed-mode', 'ed-time', 'ed-interval', 'ed-cron'].forEach(id => {
    document.getElementById(id)?.addEventListener('change', () => { syncEditorModeFields(); previewEditorCron(); });
  });
  document.querySelectorAll('input[name="ed-day"]').forEach(cb => cb.addEventListener('change', previewEditorCron));

  document.getElementById('btn-save-pipeline')?.addEventListener('click', async () => {
    const scope = document.getElementById('ed-scope').value;
    const target = document.getElementById('ed-scope-id').value.trim();
    const runConfig = {
      ...editingRunConfig,
      targetPlatform: document.getElementById('ed-platform').value,
      testScope: scope,
      scopeId: scope === 'class' ? '' : target,
      customClass: scope === 'class' ? target : '',
      headless: true,
      runType: 'nightly'
    };
    const days = [...document.querySelectorAll('input[name="ed-day"]:checked')].map(c => c.value);
    try {
      await apiPost('/api/schedules', {
        id: document.getElementById('ed-id').value || undefined,
        name: document.getElementById('ed-name').value,
        description: document.getElementById('ed-desc').value,
        enabled: document.getElementById('ed-enabled').checked,
        autoAllure: document.getElementById('ed-auto-allure').checked,
        autoPruneKeep: Number(document.getElementById('ed-prune').value),
        scheduleType: document.getElementById('ed-mode').value,
        timeOfDay: document.getElementById('ed-time').value,
        intervalMinutes: Number(document.getElementById('ed-interval').value),
        cronExpression: document.getElementById('ed-cron').value,
        daysOfWeek: days,
        runConfig
      });
      document.getElementById('pipeline-editor-card').classList.add('hidden');
      showToast('Pipeline saved');
      await refreshSchedules();
    } catch (e) { showToast('Save failed: ' + e.message); }
  });

  document.getElementById('btn-pause-all-sched')?.addEventListener('click', async () => {
    const paused = !Boolean(state.schedules?.summary?.schedulerPaused);
    await apiPost('/api/schedules/scheduler-state', { paused });
    await refreshSchedules();
  });
  document.getElementById('pipeline-search')?.addEventListener('input', () => renderPipelines());
  document.getElementById('pipeline-filter')?.addEventListener('change', () => renderPipelines());

  document.getElementById('btn-export-bundle')?.addEventListener('click', async () => {
    try {
      const bundle = await apiGet('/api/schedules/export-bundle');
      const blob = new Blob([JSON.stringify(bundle, null, 2)], { type: 'application/json' });
      const url = URL.createObjectURL(blob);
      const a = document.createElement('a');
      a.href = url;
      a.download = 'shaft-pipeline-templates.json';
      a.click();
      setTimeout(() => URL.revokeObjectURL(url), 1000);
    } catch (e) { showToast('Export failed: ' + e.message); }
  });

  document.getElementById('btn-import-bundle')?.addEventListener('click', () => document.getElementById('import-bundle-file').click());
  document.getElementById('import-bundle-file')?.addEventListener('change', async e => {
    const file = e.target.files?.[0];
    if (!file) return;
    try {
      const json = JSON.parse(await file.text());
      const res = await apiPost('/api/schedules/import', json);
      showToast(`Imported ${res.importedCount} pipeline(s)`);
      await refreshSchedules();
    } catch (err) { showToast('Import error: ' + err.message); }
    e.target.value = '';
  });

  Object.assign(D, { renderPipelines, refreshSchedules, openPipelineEditorFromRunner });
})();
