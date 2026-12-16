(() => {
  const D = window.ShaftDash;
  const { state, apiGet, apiPost, esc, showToast, switchTab } = D;

  let headlessUserTouched = false;

  function initRunnerPickers() {
    const cat = state.catalog || {};
    const scopes = cat.scopes || [];
    const scopeSel = document.getElementById('run-scope');
    const prevScope = scopeSel.value;
    scopeSel.innerHTML = scopes.map(sc => `<option value="${esc(sc.id)}">${esc(sc.label)}</option>`).join('');
    if (prevScope && scopes.some(s => s.id === prevScope)) {
      scopeSel.value = prevScope;
    }

    const profSel = document.getElementById('run-profile');
    const prevProf = profSel.value;
    const profiles = cat.profiles || [];
    profSel.innerHTML = ['<option value="">Default properties</option>',
      ...profiles.map(p => `<option value="${esc(p)}">${esc(p)}</option>`)].join('');
    if (prevProf && profiles.includes(prevProf)) {
      profSel.value = prevProf;
    }

    const clsSel = document.getElementById('run-custom-class');
    const prevCls = clsSel.value;
    const classes = cat.classes || [];
    clsSel.innerHTML = classes.map(c =>
      `<option value="${esc(c.className)}">${esc(c.simpleName)} (${(c.methods || []).length} tests)</option>`
    ).join('');
    if (prevCls && classes.some(c => c.className === prevCls)) {
      clsSel.value = prevCls;
    }
    renderYamlParameters();
    renderGroupMultiGrid();
    populateCustomMethods();
    populateScopeOptions();
  }

  async function syncInitialHeadlessDefault() {
    if (headlessUserTouched) return;
    try {
      const data = await apiPost('/api/runner/preview', {
        targetPlatform: document.getElementById('run-platform')?.value || 'web',
        runType: document.getElementById('run-type')?.value || 'immediate',
        testScope: document.getElementById('run-scope')?.value || 'all'
      });
      const cb = document.getElementById('run-headless');
      if (cb && typeof data.headless === 'boolean') {
        cb.checked = data.headless;
      }
    } catch (_) { /* keep current checkbox state */ }
  }

  function renderYamlParameters() {
    const wrap = document.getElementById('yaml-params-wrap');
    if (!wrap) return;
    const params = state.config?.parameters || [];
    if (params.length === 0) {
      wrap.classList.add('hidden');
      wrap.innerHTML = '';
      return;
    }
    wrap.classList.remove('hidden');
    wrap.innerHTML = `<div class="form-row-2">${params.map(p => {
      if (p.type === 'select' && (p.options || []).length > 0) {
        const opts = p.options.map(o => `<option value="${esc(o)}" ${o === p.default ? 'selected' : ''}>${esc(o)}</option>`).join('');
        return `<label class="field"><span>${esc(p.label || p.key)}</span><select class="yaml-param-input" data-param-key="${esc(p.key)}">${opts}</select></label>`;
      }
      if (p.type === 'boolean') {
        const checked = String(p.default || '').toLowerCase() === 'true' ? 'checked' : '';
        return `<label class="field checkbox-field"><span>${esc(p.label || p.key)}</span><label class="checkbox-inline"><input type="checkbox" class="yaml-param-input" data-param-key="${esc(p.key)}" ${checked}> Enabled</label></label>`;
      }
      return `<label class="field"><span>${esc(p.label || p.key)}</span><input type="text" class="yaml-param-input" data-param-key="${esc(p.key)}" value="${esc(p.default || '')}"></label>`;
    }).join('')}</div>`;
    wrap.querySelectorAll('.yaml-param-input').forEach(el => {
      el.addEventListener('change', () => updatePreview());
    });
  }

  function renderGroupMultiGrid() {
    const grid = document.getElementById('group-multi-grid');
    if (!grid) return;
    const groups = state.catalog?.groups || [];
    grid.innerHTML = groups.map(g => {
      const checked = state.selectedGroups.includes(g) ? 'checked' : '';
      return `<label class="checkbox-inline"><input type="checkbox" class="group-multi-cb" value="${esc(g)}" ${checked}> <span>${esc(g)}</span></label>`;
    }).join('') || '<span class="muted">No @Test groups or Cucumber @tags found.</span>';
    grid.querySelectorAll('.group-multi-cb').forEach(cb => {
      cb.addEventListener('change', () => {
        if (cb.checked && !state.selectedGroups.includes(cb.value)) {
          state.selectedGroups.push(cb.value);
        } else if (!cb.checked) {
          state.selectedGroups = state.selectedGroups.filter(v => v !== cb.value);
        }
        updatePreview().catch(() => {});
      });
    });
  }

  function populateCustomMethods(preferred) {
    const clsName = document.getElementById('run-custom-class').value;
    const cls = (state.catalog?.classes || []).find(c => c.className === clsName);
    const mSel = document.getElementById('run-custom-method');
    const opts = ['<option value="">All methods in class</option>'];
    if (cls) {
      (cls.methods || []).forEach(m => opts.push(`<option value="${esc(m.name)}">${esc(m.name)}</option>`));
    }
    mSel.innerHTML = opts.join('');
    if (preferred) {
      mSel.value = preferred;
    }
  }

  function populateScopeOptions(preferredId) {
    const scope = document.getElementById('run-scope').value;
    const wrapPicker = document.getElementById('scope-picker-wrap');
    const wrapCustom = document.getElementById('custom-picker-wrap');
    const wrapGroups = document.getElementById('group-multi-wrap');
    const label = document.getElementById('scope-picker-label');
    const sel = document.getElementById('run-scope-id');
    const q = (document.getElementById('scope-search').value || '').toLowerCase();
    const cat = state.catalog || {};

    const showPicker = scope === 'suite' || scope === 'group' || scope === 'feature';
    wrapPicker.classList.toggle('hidden', !showPicker);
    wrapCustom.classList.toggle('hidden', scope !== 'class');
    wrapGroups?.classList.toggle('hidden', scope !== 'group');

    let items = [];
    if (scope === 'suite') {
      label.textContent = 'Select TestNG Suite XML';
      items = (cat.suites || []).map(s => ({ id: s.suitePath, text: `${s.name} — ${s.suitePath}` }));
    } else if (scope === 'feature') {
      label.textContent = 'Select Cucumber .feature File';
      items = (cat.features || []).map(f => ({ id: f.featurePath, text: `${f.name} — ${f.featurePath}` }));
    } else if (scope === 'group') {
      label.textContent = 'Primary Group / @Tag (or pick multiple below)';
      items = (cat.groups || []).map(g => ({ id: g, text: g }));
    }
    const filtered = items.filter(it => !q || it.text.toLowerCase().includes(q));
    sel.innerHTML = filtered.map(it => `<option value="${esc(it.id)}">${esc(it.text)}</option>`).join('');
    if (preferredId && filtered.some(it => it.id === preferredId)) {
      sel.value = preferredId;
    }
  }

  function renderBatchPicker() {
    const wrap = document.getElementById('batch-picker-wrap');
    const grid = document.getElementById('batch-items-grid');
    wrap.classList.toggle('hidden', !state.batchMode);
    if (!grid) return;

    const cat = state.catalog || {};
    const items = [
      ...(cat.suites || []).map(s => ({ id: s.suitePath, label: `Suite: ${s.name}` })),
      ...(cat.classes || []).slice(0, 60).map(c => ({ id: c.className, label: `Class: ${c.simpleName}` }))
    ];
    grid.innerHTML = items.map(it => {
      const checked = state.selectedBatchItems.includes(it.id) ? 'checked' : '';
      return `<label class="checkbox-inline"><input type="checkbox" class="batch-item-cb" value="${esc(it.id)}" ${checked}> <span>${esc(it.label)}</span></label>`;
    }).join('') || '<span class="muted">No suites or classes discovered.</span>';

    grid.querySelectorAll('.batch-item-cb').forEach(cb => {
      cb.addEventListener('change', () => {
        if (cb.checked && !state.selectedBatchItems.includes(cb.value)) {
          state.selectedBatchItems.push(cb.value);
        } else if (!cb.checked) {
          state.selectedBatchItems = state.selectedBatchItems.filter(v => v !== cb.value);
        }
        updatePreview().catch(() => {});
      });
    });
  }

  function syncTargetUiVisibility() {
    const target = document.getElementById('run-target')?.value || 'local';
    const platform = document.getElementById('run-platform')?.value || 'web';
    const showCloudApps = (target === 'browserstack' || target === 'saucelabs' || target === 'lambdatest')
      && (platform === 'android' || platform === 'ios');
    document.getElementById('cloud-apps-wrap')?.classList.toggle('hidden', !showCloudApps);
  }

  async function refreshCloudApps(forceRefresh = false) {
    const target = document.getElementById('run-target')?.value || 'local';
    const platform = document.getElementById('run-platform')?.value || 'web';
    if (!['browserstack', 'saucelabs', 'lambdatest'].includes(target)) return;
    try {
      const data = await apiGet(`/api/cloud/apps?provider=${encodeURIComponent(target)}&os=${encodeURIComponent(platform)}&refresh=${forceRefresh ? '1' : '0'}`);
      const sel = document.getElementById('run-cloud-app');
      if (!sel) return;
      const apps = data.apps || [];
      sel.innerHTML = ['<option value="">Use configured/default app</option>',
        ...apps.map(a => `<option value="${esc(a.appUrl)}">${esc(a.name)} (${esc(a.version || a.appUrl)})</option>`)].join('');
    } catch (e) {
      showToast('Cloud apps: ' + e.message);
    }
  }

  function collectRunPayload() {
    const parameters = {};
    document.querySelectorAll('.yaml-param-input').forEach(el => {
      const key = el.dataset.paramKey;
      if (!key) return;
      parameters[key] = el.type === 'checkbox' ? String(el.checked) : el.value;
    });
    const matrixBrowsers = (document.getElementById('matrix-browsers')?.value || 'chrome')
      .split(',').map(s => s.trim()).filter(Boolean);
    const matrixTargets = (document.getElementById('matrix-targets')?.value || 'local')
      .split(',').map(s => s.trim()).filter(Boolean);

    return {
      targetPlatform: document.getElementById('run-platform').value,
      target: document.getElementById('run-target')?.value || 'local',
      cloudAppUrl: document.getElementById('run-cloud-app')?.value || '',
      runType: document.getElementById('run-type').value,
      testScope: document.getElementById('run-scope').value || 'all',
      scopeId: document.getElementById('run-scope-id').value || '',
      groups: [...state.selectedGroups],
      customClass: document.getElementById('run-custom-class').value || '',
      customMethod: document.getElementById('run-custom-method').value || '',
      browser: document.getElementById('run-browser').value,
      headless: document.getElementById('run-headless').checked,
      profile: document.getElementById('run-profile').value || '',
      parameters,
      batchMode: state.batchMode,
      stopOnFailure: document.getElementById('batch-stop-on-fail').checked,
      batchItems: [...state.selectedBatchItems],
      matrixMode: state.matrixMode,
      browsers: matrixBrowsers,
      targets: matrixTargets
    };
  }

  async function updatePreview() {
    syncTargetUiVisibility();
    const payload = collectRunPayload();
    try {
      const endpoint = payload.matrixMode
        ? '/api/runner/matrix/preview'
        : (payload.batchMode ? '/api/runner/batch/preview' : '/api/runner/preview');
      const data = await apiPost(endpoint, payload);
      state.lastPreview = data;
      document.getElementById('preview-command').textContent = data.commandPreview || '';

      const valid = Boolean(data.suiteValid && data.canExecuteLocally);
      const badge = document.getElementById('preview-validity-badge');
      badge.className = 'badge ' + (valid ? 'badge-ok' : 'badge-warn');
      badge.textContent = valid ? 'Ready' : 'Attention';

      const warnings = data.warnings || [];
      const warnBox = document.getElementById('runner-warnings');
      warnBox.classList.toggle('hidden', warnings.length === 0);
      warnBox.innerHTML = warnings.map(w => `<div>${esc(w)}</div>`).join('');

      const effectiveHeadless = typeof data.headless === 'boolean' ? data.headless : payload.headless;
      document.getElementById('pre-run-readiness').innerHTML = `
        <span class="badge badge-info">Build: ${esc((data.buildTool || state.catalog?.buildTool || 'auto').toUpperCase())}</span>
        <span class="badge badge-info">Platform: ${esc(payload.targetPlatform.toUpperCase())}</span>
        <span class="badge badge-info">Target: ${esc(payload.target.toUpperCase())}</span>
        <span class="badge ${effectiveHeadless ? 'badge-info' : 'badge-ok'}">${effectiveHeadless ? 'Headless' : 'Headed'}</span>
      `;
    } catch (e) {
      document.getElementById('preview-command').textContent = e.message;
      const badge = document.getElementById('preview-validity-badge');
      badge.className = 'badge badge-err';
      badge.textContent = 'Invalid';
    }
  }

  function selectRunnerScope(scope, scopeId) {
    state.batchMode = false;
    state.matrixMode = false;
    document.getElementById('run-batch-mode').checked = false;
    if (document.getElementById('run-matrix-mode')) document.getElementById('run-matrix-mode').checked = false;
    document.getElementById('run-scope').value = scope;
    populateScopeOptions(scopeId);
    renderBatchPicker();
    updatePreview().catch(() => {});
  }

  function selectRunnerClass(fqcn) {
    state.batchMode = false;
    state.matrixMode = false;
    document.getElementById('run-batch-mode').checked = false;
    if (document.getElementById('run-matrix-mode')) document.getElementById('run-matrix-mode').checked = false;
    document.getElementById('run-scope').value = 'class';
    populateScopeOptions();
    document.getElementById('run-custom-class').value = fqcn;
    populateCustomMethods();
    renderBatchPicker();
    updatePreview().catch(() => {});
  }

  document.getElementById('run-headless')?.addEventListener('change', () => {
    headlessUserTouched = true;
    updatePreview();
  });
  document.getElementById('run-type')?.addEventListener('change', e => {
    if (!headlessUserTouched) {
      document.getElementById('run-headless').checked = e.target.value === 'nightly';
    }
    updatePreview();
  });
  ['run-platform', 'run-target', 'run-cloud-app', 'run-profile', 'run-browser', 'run-scope-id', 'run-custom-method', 'matrix-browsers', 'matrix-targets']
    .forEach(id => document.getElementById(id)?.addEventListener('change', () => updatePreview()));

  document.getElementById('btn-refresh-cloud-apps')?.addEventListener('click', () => refreshCloudApps(true));
  document.getElementById('run-scope')?.addEventListener('change', () => {
    populateScopeOptions();
    updatePreview();
  });
  document.getElementById('scope-search')?.addEventListener('input', () => {
    populateScopeOptions();
    updatePreview();
  });
  document.getElementById('run-custom-class')?.addEventListener('change', () => {
    populateCustomMethods();
    updatePreview();
  });
  document.getElementById('run-batch-mode')?.addEventListener('change', e => {
    state.batchMode = e.target.checked;
    if (state.batchMode) {
      state.matrixMode = false;
      const matCb = document.getElementById('run-matrix-mode');
      if (matCb) matCb.checked = false;
      document.getElementById('matrix-picker-wrap')?.classList.add('hidden');
    }
    renderBatchPicker();
    updatePreview();
  });
  document.getElementById('run-matrix-mode')?.addEventListener('change', e => {
    state.matrixMode = e.target.checked;
    document.getElementById('matrix-picker-wrap')?.classList.toggle('hidden', !state.matrixMode);
    if (state.matrixMode) {
      state.batchMode = false;
      const batchCb = document.getElementById('run-batch-mode');
      if (batchCb) batchCb.checked = false;
      renderBatchPicker();
    }
    updatePreview();
  });
  document.getElementById('btn-batch-clear')?.addEventListener('click', () => {
    state.selectedBatchItems = [];
    renderBatchPicker();
    updatePreview();
  });

  document.getElementById('btn-start-run')?.addEventListener('click', async () => {
    const payload = collectRunPayload();
    try {
      const endpoint = payload.matrixMode
        ? '/api/runner/matrix/start'
        : (payload.batchMode ? '/api/runner/batch/start' : '/api/runner/start');
      const res = await apiPost(endpoint, payload);
      state.hudDismissed = false;
      showToast(res.message || 'Test run started');
      switchTab('monitor');
      D.pollLiveProgress?.();
    } catch (e) { showToast('Run error: ' + e.message); }
  });

  document.getElementById('btn-copy-cli')?.addEventListener('click', () => {
    const cmd = document.getElementById('preview-command').textContent;
    D.copyText?.(cmd, 'CLI command copied');
  });

  document.getElementById('btn-schedule-this-run')?.addEventListener('click', () => {
    D.openPipelineEditorFromRunner?.(collectRunPayload());
    switchTab('pipelines');
  });

  Object.assign(D, {
    initRunnerPickers,
    syncInitialHeadlessDefault,
    renderBatchPicker,
    collectRunPayload,
    updatePreview,
    selectRunnerScope,
    selectRunnerClass
  });
})();
