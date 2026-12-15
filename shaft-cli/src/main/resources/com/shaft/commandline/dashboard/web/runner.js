(() => {
  const D = window.ShaftDash;
  const { state, apiPost, esc, showToast, switchTab } = D;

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
    populateCustomMethods();
    populateScopeOptions();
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
    const label = document.getElementById('scope-picker-label');
    const sel = document.getElementById('run-scope-id');
    const q = (document.getElementById('scope-search').value || '').toLowerCase();
    const cat = state.catalog || {};

    const showPicker = scope === 'suite' || scope === 'group';
    wrapPicker.classList.toggle('hidden', !showPicker);
    wrapCustom.classList.toggle('hidden', scope !== 'class');

    let items = [];
    if (scope === 'suite') {
      label.textContent = 'Select TestNG Suite XML';
      items = (cat.suites || []).map(s => ({ id: s.suitePath, text: `${s.name} — ${s.suitePath}` }));
    } else if (scope === 'group') {
      label.textContent = 'Select Group / Tag';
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

  function collectRunPayload() {
    return {
      targetPlatform: document.getElementById('run-platform').value,
      runType: document.getElementById('run-type').value,
      testScope: document.getElementById('run-scope').value || 'all',
      scopeId: document.getElementById('run-scope-id').value || '',
      customClass: document.getElementById('run-custom-class').value || '',
      customMethod: document.getElementById('run-custom-method').value || '',
      browser: document.getElementById('run-browser').value,
      headless: document.getElementById('run-headless').checked,
      profile: document.getElementById('run-profile').value || '',
      batchMode: state.batchMode,
      stopOnFailure: document.getElementById('batch-stop-on-fail').checked,
      batchItems: [...state.selectedBatchItems]
    };
  }

  async function updatePreview() {
    const payload = collectRunPayload();
    try {
      const endpoint = payload.batchMode ? '/api/runner/batch/preview' : '/api/runner/preview';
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

      document.getElementById('pre-run-readiness').innerHTML = `
        <span class="badge badge-info">Build: ${esc((state.catalog?.buildTool || 'auto').toUpperCase())}</span>
        <span class="badge badge-info">Platform: ${esc(payload.targetPlatform.toUpperCase())}</span>
        <span class="badge ${payload.headless ? 'badge-info' : 'badge-ok'}">${payload.headless ? 'Headless' : 'Headed'}</span>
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
    document.getElementById('run-batch-mode').checked = false;
    document.getElementById('run-scope').value = scope;
    populateScopeOptions(scopeId);
    renderBatchPicker();
    updatePreview().catch(() => {});
  }

  function selectRunnerClass(fqcn) {
    state.batchMode = false;
    document.getElementById('run-batch-mode').checked = false;
    document.getElementById('run-scope').value = 'class';
    populateScopeOptions();
    document.getElementById('run-custom-class').value = fqcn;
    populateCustomMethods();
    renderBatchPicker();
    updatePreview().catch(() => {});
  }

  ['run-platform', 'run-type', 'run-profile', 'run-browser', 'run-headless', 'run-scope-id', 'run-custom-method']
    .forEach(id => document.getElementById(id)?.addEventListener('change', () => updatePreview()));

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
    renderBatchPicker();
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
      const endpoint = payload.batchMode ? '/api/runner/batch/start' : '/api/runner/start';
      const res = await apiPost(endpoint, payload);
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

  Object.assign(D, { initRunnerPickers, renderBatchPicker, collectRunPayload, updatePreview, selectRunnerScope, selectRunnerClass });
})();
