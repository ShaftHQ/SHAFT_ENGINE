(() => {
  const D = window.ShaftDash;
  const { state, apiPost, esc, showToast, switchTab } = D;

  let cronPreviewTimer = null;

  function setEditorDays(days) {
    const normalized = Array.isArray(days) && days.length > 0 ? days.map(d => String(d).toUpperCase()) : ['SUN'];
    document.querySelectorAll('input[name="ed-day"]').forEach(cb => {
      cb.checked = normalized.includes(cb.value.toUpperCase());
    });
    document.querySelectorAll('#ed-day-pills .day-pill[data-ed-day]').forEach(btn => {
      btn.classList.toggle('active', normalized.includes((btn.dataset.edDay || '').toUpperCase()));
    });
  }

  function selectedEditorDays() {
    const pills = [...document.querySelectorAll('#ed-day-pills .day-pill.active[data-ed-day]')];
    if (pills.length > 0) return pills.map(btn => btn.dataset.edDay);
    return [...document.querySelectorAll('input[name="ed-day"]:checked')].map(cb => cb.value);
  }

  function populateEditorMethods(preferredMethod = '') {
    const clsName = document.getElementById('ed-custom-class')?.value || '';
    const methodSel = document.getElementById('ed-custom-method');
    if (!methodSel) return;
    const classes = state.catalog?.classes || [];
    const clsObj = classes.find(c => c.className === clsName);
    const methods = clsObj?.methods || [];
    methodSel.innerHTML = '<option value="">-- Entire Class --</option>' +
      methods.map(m => {
        const name = typeof m === 'string' ? m : (m?.name || '');
        if (!name) return '';
        return `<option value="${esc(name)}">${esc(name)}()</option>`;
      }).join('');
    if (preferredMethod) methodSel.value = preferredMethod;
  }

  function populateEditorScopePickers(preferredScopeId = '', preferredClass = '', preferredMethod = '') {
    const scope = document.getElementById('ed-scope')?.value || 'all';
    const wrap = document.getElementById('ed-scope-picker-wrap');
    const idSel = document.getElementById('ed-scope-id-select');
    const idInput = document.getElementById('ed-scope-id');
    const customWrap = document.getElementById('ed-custom-wrap');
    const classSel = document.getElementById('ed-custom-class');

    if (wrap) wrap.classList.toggle('hidden', scope === 'all');
    if (customWrap) customWrap.classList.toggle('hidden', scope !== 'class');

    const catalog = state.catalog || {};
    let options = [];
    if (scope === 'suite') {
      options = (catalog.suites || []).map(s => ({
        value: s.suitePath || s.id || s.name,
        label: `${s.name || s.id} (${s.suitePath || ''})`
      }));
    } else if (scope === 'feature') {
      options = (catalog.features || []).map(f => ({
        value: f.featurePath || f.id || f.name,
        label: `${f.name || f.id} (${f.featurePath || ''})`
      }));
    } else if (scope === 'group') {
      options = (catalog.groups || []).map(g => ({
        value: String(g),
        label: String(g)
      }));
    } else if (scope === 'class') {
      const classes = catalog.classes || [];
      options = classes.map(c => ({
        value: c.className,
        label: `${c.simpleName || c.className} (${c.className})`
      }));
      if (classSel) {
        classSel.innerHTML = options.length > 0
          ? options.map(o => `<option value="${esc(o.value)}">${esc(o.label)}</option>`).join('')
          : '<option value="">-- No classes discovered --</option>';
        const targetClass = preferredClass || preferredScopeId || (options[0]?.value || '');
        if (targetClass) classSel.value = targetClass;
        populateEditorMethods(preferredMethod);
      }
    }

    if (idSel) {
      idSel.innerHTML = options.length > 0
        ? options.map(o => `<option value="${esc(o.value)}">${esc(o.label)}</option>`).join('')
        : '<option value="">-- Enter override manually --</option>';
      const desired = preferredScopeId || preferredClass || idInput?.value?.trim() || '';
      if (desired && options.some(o => o.value === desired)) {
        idSel.value = desired;
      } else if (options.length > 0 && !desired && scope !== 'all') {
        idSel.value = options[0].value;
      }
      if (idInput && idSel.value && !idInput.value.trim() && scope !== 'all') {
        idInput.value = idSel.value;
      }
    }
  }

  function syncEditorModeFields() {
    const mode = document.getElementById('ed-mode')?.value || 'nightly';
    document.getElementById('ed-time-wrap')?.classList.toggle('hidden', mode === 'interval' || mode === 'cron');
    document.getElementById('ed-interval-wrap')?.classList.toggle('hidden', mode !== 'interval');
    document.getElementById('ed-cron-wrap')?.classList.toggle('hidden', mode !== 'cron');
    document.getElementById('ed-days-wrap')?.classList.toggle('hidden', mode !== 'weekly');
  }

  function scheduleCronPreview() {
    clearTimeout(cronPreviewTimer);
    cronPreviewTimer = setTimeout(() => {
      previewEditorCron();
    }, 180);
  }

  async function previewEditorCron() {
    const previewEl = document.getElementById('ed-cron-preview');
    const nextListEl = document.getElementById('bo-cron-next-list');
    if (!previewEl) return;
    const days = selectedEditorDays();
    try {
      const res = await apiPost('/api/schedules/preview', {
        scheduleType: document.getElementById('ed-mode')?.value || 'nightly',
        timeOfDay: document.getElementById('ed-time')?.value || '02:00',
        intervalMinutes: Number(document.getElementById('ed-interval')?.value || 360),
        cronExpression: document.getElementById('ed-cron')?.value?.trim() || '0 2 * * *',
        daysOfWeek: days
      });
      previewEl.classList.remove('bo-cron-invalid');
      const rawDesc = res.scheduleDescription || res.description;
      const desc = rawDesc ? ` · ${rawDesc}` : '';
      previewEl.textContent = `Valid (${res.timezone || 'Local'}) · Cron: ${res.effectiveCron}${desc}`;
      if (nextListEl) {
        const runs = res.nextRuns || [];
        nextListEl.innerHTML = runs.length > 0
          ? `<span class="muted">Next triggers:</span> ${runs.map(r => `<span class="chip">${esc(r)}</span>`).join('')}`
          : '';
      }
    } catch (e) {
      previewEl.classList.add('bo-cron-invalid');
      previewEl.textContent = 'Invalid schedule: ' + e.message;
      if (nextListEl) nextListEl.innerHTML = '';
    }
  }

  function applyRunConfigToEditor(rc = {}) {
    const platEl = document.getElementById('ed-platform');
    const targetEl = document.getElementById('ed-target');
    const scopeEl = document.getElementById('ed-scope');
    const scopeIdEl = document.getElementById('ed-scope-id');
    const browserEl = document.getElementById('ed-browser');
    const headlessEl = document.getElementById('ed-headless');

    const scopeVal = rc.testScope === 'batch' || !rc.testScope ? 'all' : rc.testScope;
    if (platEl) platEl.value = rc.targetPlatform || 'web';
    if (targetEl) targetEl.value = rc.target || rc.executionTarget || 'local';
    if (scopeEl) scopeEl.value = ['all', 'suite', 'feature', 'class', 'group'].includes(scopeVal) ? scopeVal : 'all';
    if (scopeIdEl) scopeIdEl.value = rc.scopeId || rc.customClass || '';
    if (browserEl && rc.browser !== undefined) browserEl.value = rc.browser;
    if (headlessEl) headlessEl.checked = rc.headless !== false;

    populateEditorScopePickers(rc.scopeId || rc.customClass || '', rc.customClass || '', rc.customMethod || '');
  }

  function openEditor(existing) {
    const card = document.getElementById('pipeline-editor-card');
    if (!card) return;
    card.classList.remove('hidden');
    document.getElementById('editor-title').textContent = existing ? `Edit: ${existing.name}` : 'Create Scheduled Pipeline';
    document.getElementById('ed-id').value = existing?.id || '';
    document.getElementById('ed-name').value = existing?.name || 'Nightly Smoke Gate';
    document.getElementById('ed-desc').value = existing?.description || '';
    document.getElementById('ed-mode').value = existing?.scheduleType || 'nightly';
    document.getElementById('ed-time').value = existing?.timeOfDay || '02:00';
    document.getElementById('ed-interval').value = existing?.intervalMinutes || 360;
    document.getElementById('ed-cron').value = existing?.cronExpression || '0 2 * * *';
    document.getElementById('ed-prune').value = existing?.autoPruneKeep ?? 10;
    document.getElementById('ed-enabled').checked = existing?.enabled ?? true;
    document.getElementById('ed-auto-allure').checked = existing?.autoAllure ?? true;
    const autoPrepEl = document.getElementById('ed-auto-prepare');
    if (autoPrepEl) autoPrepEl.checked = Boolean(existing?.autoPrepareDevice);

    setEditorDays(existing?.daysOfWeek || ['SUN']);
    applyRunConfigToEditor(existing?.runConfig || {});
    syncEditorModeFields();
    previewEditorCron();
    card.scrollIntoView({ behavior: 'smooth', block: 'nearest' });
  }

  function openPipelineEditorFromRunner(cfg) {
    openEditor({
      name: `Scheduled ${(cfg.targetPlatform || 'web').toUpperCase()} (${cfg.testScope || 'all'})`,
      scheduleType: 'nightly',
      timeOfDay: '02:00',
      enabled: true,
      autoAllure: true,
      autoPrepareDevice: false,
      runConfig: { ...cfg, headless: true }
    });
    switchTab('pipelines');
  }

  function applySchedulePreset(key) {
    const nameEl = document.getElementById('ed-name');
    const modeEl = document.getElementById('ed-mode');
    const timeEl = document.getElementById('ed-time');
    const intervalEl = document.getElementById('ed-interval');
    const scopeEl = document.getElementById('ed-scope');
    if (key === 'nightly-smoke') {
      if (nameEl) nameEl.value = 'Nightly Smoke Gate (02:00)';
      if (modeEl) modeEl.value = 'nightly';
      if (timeEl) timeEl.value = '02:00';
      if (scopeEl) scopeEl.value = 'all';
    } else if (key === 'nightly-regression') {
      if (nameEl) nameEl.value = 'Nightly Full Regression (01:00)';
      if (modeEl) modeEl.value = 'nightly';
      if (timeEl) timeEl.value = '01:00';
      if (scopeEl) scopeEl.value = 'all';
    } else if (key === 'weekly-sun-wed') {
      if (nameEl) nameEl.value = 'Weekly Sun + Wed Gate (03:00)';
      if (modeEl) modeEl.value = 'weekly';
      if (timeEl) timeEl.value = '03:00';
      setEditorDays(['SUN', 'WED']);
    } else if (key === 'every-6h') {
      if (nameEl) nameEl.value = 'Every 6h Health Pulse';
      if (modeEl) modeEl.value = 'interval';
      if (intervalEl) intervalEl.value = '360';
    }
    syncEditorModeFields();
    populateEditorScopePickers();
    previewEditorCron();
  }

  async function savePipelineFromEditor() {
    const scope = document.getElementById('ed-scope')?.value || 'all';
    const scopePick = document.getElementById('ed-scope-id-select')?.value || '';
    const scopeOverride = document.getElementById('ed-scope-id')?.value?.trim() || '';
    const customClass = document.getElementById('ed-custom-class')?.value || scopeOverride || scopePick;
    const customMethod = document.getElementById('ed-custom-method')?.value || '';
    const resolvedTarget = scopeOverride || scopePick;

    const runConfig = {
      targetPlatform: document.getElementById('ed-platform')?.value || 'web',
      target: document.getElementById('ed-target')?.value || 'local',
      testScope: scope,
      scopeId: scope === 'class' ? (customClass || resolvedTarget) : resolvedTarget,
      customClass: scope === 'class' ? (customClass || resolvedTarget) : '',
      customMethod: scope === 'class' ? customMethod : '',
      browser: document.getElementById('ed-browser')?.value || 'chrome',
      headless: Boolean(document.getElementById('ed-headless')?.checked ?? true)
    };
    const days = selectedEditorDays();
    const btn = document.getElementById('btn-save-pipeline');
    D.setButtonBusy?.(btn, true, 'Saving...');
    try {
      await D.withActivity?.('Saving scheduled pipeline...', () => apiPost('/api/schedules', {
        id: document.getElementById('ed-id')?.value || undefined,
        name: document.getElementById('ed-name')?.value || '',
        description: document.getElementById('ed-desc')?.value || '',
        enabled: Boolean(document.getElementById('ed-enabled')?.checked),
        autoAllure: Boolean(document.getElementById('ed-auto-allure')?.checked),
        autoPrepareDevice: Boolean(document.getElementById('ed-auto-prepare')?.checked),
        autoPruneKeep: Number(document.getElementById('ed-prune')?.value || 0),
        scheduleType: document.getElementById('ed-mode')?.value || 'nightly',
        timeOfDay: document.getElementById('ed-time')?.value || '02:00',
        intervalMinutes: Number(document.getElementById('ed-interval')?.value || 360),
        cronExpression: document.getElementById('ed-cron')?.value?.trim() || '',
        daysOfWeek: days,
        runConfig
      }));
      document.getElementById('pipeline-editor-card')?.classList.add('hidden');
      showToast('Pipeline saved.');
      if (D.refreshSchedules) await D.refreshSchedules();
    } catch (e) {
      showToast('Save failed: ' + e.message);
    } finally {
      D.setButtonBusy?.(btn, false);
    }
  }

  document.getElementById('btn-new-pipeline')?.addEventListener('click', () => openEditor(null));
  document.getElementById('btn-close-editor')?.addEventListener('click', () => {
    document.getElementById('pipeline-editor-card')?.classList.add('hidden');
  });
  document.getElementById('btn-import-from-runner')?.addEventListener('click', () => {
    const cfg = D.collectRunPayload ? D.collectRunPayload() : {};
    applyRunConfigToEditor({ ...cfg, headless: true });
    showToast('Imported run configuration from Run Tests.');
  });

  ['ed-mode', 'ed-time', 'ed-interval', 'ed-cron'].forEach(id => {
    const el = document.getElementById(id);
    el?.addEventListener('change', () => { syncEditorModeFields(); previewEditorCron(); });
    el?.addEventListener('input', () => { syncEditorModeFields(); scheduleCronPreview(); });
  });

  document.querySelectorAll('#ed-day-pills .day-pill[data-ed-day]').forEach(btn => {
    btn.addEventListener('click', () => {
      const active = !btn.classList.contains('active');
      btn.classList.toggle('active', active);
      const day = btn.dataset.edDay;
      const cb = document.querySelector(`input[name="ed-day"][value="${day}"]`);
      if (cb) cb.checked = active;
      previewEditorCron();
    });
  });

  document.querySelectorAll('input[name="ed-day"]').forEach(cb => {
    cb.addEventListener('change', () => {
      const btn = document.querySelector(`#ed-day-pills .day-pill[data-ed-day="${cb.value}"]`);
      if (btn) btn.classList.toggle('active', cb.checked);
      previewEditorCron();
    });
  });

  document.getElementById('ed-scope')?.addEventListener('change', () => {
    const idInput = document.getElementById('ed-scope-id');
    if (idInput) idInput.value = '';
    populateEditorScopePickers();
  });
  document.getElementById('ed-scope-id-select')?.addEventListener('change', e => {
    const idInput = document.getElementById('ed-scope-id');
    if (idInput && e.target.value) idInput.value = e.target.value;
    if (document.getElementById('ed-scope')?.value === 'class') {
      const clsSel = document.getElementById('ed-custom-class');
      if (clsSel && e.target.value) {
        clsSel.value = e.target.value;
        populateEditorMethods('');
      }
    }
  });
  document.getElementById('ed-custom-class')?.addEventListener('change', e => {
    const idInput = document.getElementById('ed-scope-id');
    const idSel = document.getElementById('ed-scope-id-select');
    if (idInput) idInput.value = e.target.value;
    if (idSel) idSel.value = e.target.value;
    populateEditorMethods('');
  });

  document.querySelectorAll('[data-sched-preset]').forEach(btn => {
    btn.addEventListener('click', () => applySchedulePreset(btn.dataset.schedPreset));
  });

  document.getElementById('btn-save-pipeline')?.addEventListener('click', savePipelineFromEditor);

  Object.assign(D, {
    openEditor,
    openPipelineEditorFromRunner,
    syncEditorModeFields,
    previewEditorCron
  });
})();
