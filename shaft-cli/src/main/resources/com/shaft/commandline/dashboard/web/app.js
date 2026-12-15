(() => {
  const D = window.ShaftDash;
  const { state, apiGet, esc, showToast, switchTab } = D;

  const AI_SETUP_PROMPT =
    'Audit this SHAFT automation workstation: verify JDK 21+/25, Maven/Gradle wrappers, Allure CLI, Playwright browsers, and (if testing mobile) Android SDK/ADB/AVD or macOS Xcode Simulators + Appium, then run `shaft-cli dashboard --self-test` to verify local readiness.';

  document.querySelectorAll('.nav-tab').forEach(btn => {
    btn.addEventListener('click', () => switchTab(btn.dataset.tab));
  });

  async function loadAll() {
    const [sys, cat, res, arch, tasks, sched] = await Promise.all([
      apiGet('/api/system?fast=1'),
      apiGet('/api/catalog'),
      apiGet('/api/results'),
      apiGet('/api/results/archives').catch(() => ({ archives: [] })),
      apiGet('/api/tasks'),
      apiGet('/api/schedules').catch(() => ({ summary: {}, pipelines: [], recentActivity: [] }))
    ]);
    state.system = sys;
    state.catalog = cat;
    state.catalogFetchedAt = Date.now();
    state.results = res;
    state.archives = arch.archives || [];
    state.archiveTrend = arch.trendSummary || null;
    state.schedules = sched;

    renderHeader();
    renderOverview();
    renderEnvironment();
    D.initRunnerPickers?.();
    D.renderBatchPicker?.();
    D.renderPipelines?.();
    await D.updatePreview?.();
    D.renderArchiveOptions?.();
    D.renderResults?.();
    D.renderLiveProgress?.(tasks.liveProgress || null);
    document.body.dataset.dashboardReady = 'true';

    const fullSys = await apiGet('/api/system');
    state.system = fullSys;
    renderHeader();
    renderOverview();
    renderEnvironment();
    document.body.dataset.systemFullReady = 'true';
  }

  async function refreshCatalog({ silent = false } = {}) {
    const cat = await apiGet('/api/catalog');
    state.catalog = cat;
    state.catalogFetchedAt = Date.now();
    renderOverview();
    renderEnvironment();
    D.initRunnerPickers?.();
    D.renderBatchPicker?.();
    await D.updatePreview?.();
    if (!silent) {
      showToast(`Catalog refreshed (${cat.totalSuites} suites, ${cat.totalTestClasses} classes, ${cat.totalTestMethods} tests)`);
    }
  }

  function renderHeader() {
    const host = state.system?.host || {};
    document.getElementById('host-summary').textContent =
      `${host.osName || 'OS'} (${host.arch || ''}) · JVM ${host.currentJvmMajor || ''} · ${host.repoRoot || ''}`;

    const buildPill = document.getElementById('pill-build');
    const tool = (state.catalog?.buildTool || host.buildTool || 'none').toUpperCase();
    buildPill.className = 'status-pill ' + (tool === 'NONE' ? 'pill-warn' : 'pill-info');
    buildPill.textContent = `Build: ${tool}`;

    const appium = state.system?.runtime?.appium || {};
    const appPill = document.getElementById('pill-appium');
    appPill.className = 'status-pill ' + (appium.ready ? 'pill-ok' : 'pill-neutral');
    appPill.textContent = appium.ready ? 'Appium :4723 Ready' : 'Appium :4723 Idle';
  }

  function renderOverview() {
    const sys = state.system || {};
    const cat = state.catalog || {};
    const sum = sys.summary || { ready: 0, applicable: 0 };
    const readinessPct = sum.applicable > 0 ? Math.round((sum.ready / sum.applicable) * 100) : 0;
    const schedSum = state.schedules?.summary || {};
    const archCount = state.archives?.length || 0;

    document.getElementById('step-discovery-desc').textContent =
      `Discovered ${cat.totalSuites || 0} TestNG suites, ${cat.totalTestClasses || 0} test classes, and ${cat.totalTestMethods || 0} test methods.`;

    document.getElementById('overview-kpis').innerHTML = `
      <div class="kpi-card">
        <div class="kpi-label">Workstation Readiness</div>
        <div class="kpi-value">${sum.ready} / ${sum.applicable} Ready</div>
        <div class="kpi-sub">${esc((sys.host?.osFamily || '').toUpperCase())} (${esc(sys.host?.arch || '')}) · ${readinessPct}% verified</div>
        <div class="progress-track"><div class="progress-fill" style="width:${readinessPct}%"></div></div>
      </div>
      <div class="kpi-card">
        <div class="kpi-label">Test Suites &amp; Classes</div>
        <div class="kpi-value">${cat.totalSuites || 0} Suites · ${cat.totalTestClasses || 0} Classes</div>
        <div class="kpi-sub">${cat.totalTestMethods || 0} test methods · ${cat.totalGroups || 0} groups/tags</div>
      </div>
      <div class="kpi-card">
        <div class="kpi-label">Property Profiles</div>
        <div class="kpi-value">${cat.totalProfiles || 0} Profiles</div>
        <div class="kpi-sub">${(cat.propertyFiles || []).length} root .properties files · Build: ${esc((cat.buildTool || 'none').toUpperCase())}</div>
      </div>
      <div class="kpi-card">
        <div class="kpi-label">Pipelines &amp; Archives</div>
        <div class="kpi-value">${schedSum.totalPipelines || 0} Pipelines</div>
        <div class="kpi-sub">${schedSum.enabledPipelines || 0} enabled · ${archCount} archived run(s)</div>
      </div>
    `;

    renderOverviewSuites();
    renderOverviewClasses();
  }

  function renderOverviewSuites() {
    const q = (document.getElementById('overview-suite-search')?.value || '').trim().toLowerCase();
    const suites = (state.catalog?.suites || []).filter(s =>
      !q || s.name.toLowerCase().includes(q) || s.suitePath.toLowerCase().includes(q));
    document.getElementById('overview-suites-body').innerHTML = suites.map(s => `
      <tr>
        <td><strong>${esc(s.name)}</strong></td>
        <td><code>${esc(s.suitePath)}</code></td>
        <td>${s.estimatedTests || 0}</td>
        <td><button class="btn btn-secondary btn-xs" data-cfg-suite="${esc(s.suitePath)}">Configure</button></td>
      </tr>
    `).join('') || '<tr><td colspan="4" class="muted">No TestNG suite XMLs found under src/test/resources/.</td></tr>';

    document.querySelectorAll('[data-cfg-suite]').forEach(btn => {
      btn.addEventListener('click', () => {
        D.selectRunnerScope?.('suite', btn.dataset.cfgSuite);
        switchTab('runner');
      });
    });
  }

  function renderOverviewClasses() {
    const q = (document.getElementById('overview-class-search')?.value || '').trim().toLowerCase();
    const classes = (state.catalog?.classes || []).filter(c =>
      !q || c.className.toLowerCase().includes(q) || c.simpleName.toLowerCase().includes(q));
    document.getElementById('overview-classes-body').innerHTML = classes.slice(0, 120).map(c => `
      <tr>
        <td><strong>${esc(c.simpleName)}</strong><div class="muted">${esc(c.packageName)}</div></td>
        <td><span class="badge badge-info">${esc(c.framework)}</span></td>
        <td>${(c.methods || []).length}</td>
        <td><button class="btn btn-secondary btn-xs" data-cfg-class="${esc(c.className)}">Configure</button></td>
      </tr>
    `).join('') || '<tr><td colspan="4" class="muted">No *Test*.java classes found under src/test/java/.</td></tr>';

    document.querySelectorAll('[data-cfg-class]').forEach(btn => {
      btn.addEventListener('click', () => {
        D.selectRunnerClass?.(btn.dataset.cfgClass);
        switchTab('runner');
      });
    });
  }

  function renderEnvironment() {
    const sys = state.system || {};
    const host = sys.host || {};
    const rt = sys.runtime || {};
    const checks = sys.checks || [];
    const missingCount = checks.filter(c => c.applicable && c.status !== 'ok').length;
    const badge = document.getElementById('nav-env-badge');
    if (badge) {
      badge.textContent = String(missingCount);
      badge.classList.toggle('hidden', missingCount === 0);
    }

    document.getElementById('env-host-banner').innerHTML =
      `<strong>${esc((host.osName || 'Host'))} (${esc(host.arch || '')}):</strong> JVM ${esc(host.currentJvmVersion || '')} · Build tool: <code>${esc((host.buildTool || 'none').toUpperCase())}</code>`;

    document.getElementById('runtime-telemetry').innerHTML = `
      <div class="telemetry-box"><div class="t-title">Repository Root</div><div><code>${esc(host.repoRoot || '')}</code></div></div>
      <div class="telemetry-box"><div class="t-title">Appium (:4723)</div><div>${esc(rt.appium?.message || 'Idle')}</div></div>
      <div class="telemetry-box"><div class="t-title">ADB Devices / AVDs</div><div>${(rt.adbDevices || []).length} device(s) · ${(rt.avds || []).length} AVD(s)</div></div>
      <div class="telemetry-box"><div class="t-title">iOS Simulators</div><div>${(rt.simulators || []).length} available</div></div>
    `;

    document.getElementById('setup-checks-list').innerHTML = checks.map(c => {
      const cls = c.status === 'ok' ? 'badge-ok' : (c.status === 'warn' ? 'badge-warn' : (c.status === 'info' ? 'badge-info' : 'badge-err'));
      const lbl = c.status === 'ok' ? 'Ready' : (c.status === 'warn' ? 'Attention' : (c.status === 'info' ? 'Optional' : 'Missing'));
      const fixBtn = c.fixCommand
        ? `<button class="btn btn-secondary btn-xs" data-copy-fix="${esc(c.fixCommand)}">Copy Fix</button>`
        : '';
      return `<div class="check-item">
        <div>
          <div class="check-item-title">${esc(c.label)}</div>
          <div class="check-item-detail">${esc(c.detail)}</div>
          ${c.hint ? `<div class="check-item-hint">${esc(c.hint)}</div>` : ''}
        </div>
        <div class="btn-group">${fixBtn}<span class="badge ${cls}">${lbl}</span></div>
      </div>`;
    }).join('');

    document.querySelectorAll('[data-copy-fix]').forEach(btn => {
      btn.addEventListener('click', () => copyText(btn.dataset.copyFix, 'Fix command copied'));
    });

    const profiles = state.catalog?.profiles || [];
    const propFiles = state.catalog?.propertyFiles || [];
    document.getElementById('env-profiles-list').innerHTML = [
      ...profiles.map(p => `<div class="check-item"><span>Profile: <code>${esc(p)}</code></span><span class="badge badge-info">Profile</span></div>`),
      ...propFiles.map(f => `<div class="check-item"><span><code>${esc(f)}</code></span><span class="badge badge-ok">File</span></div>`)
    ].join('') || '<div class="muted">No SHAFT property files discovered.</div>';

    const devicesHtml = [
      ...(rt.adbDevices || []).map(d => `<div class="check-item"><span>ADB: <code>${esc(d.serial)}</code></span><span class="badge badge-ok">${esc(d.state)}</span></div>`),
      ...(rt.avds || []).map(a => `<div class="check-item"><span>AVD: <code>${esc(a)}</code></span><span class="badge badge-info">Emulator</span></div>`),
      ...(rt.simulators || []).slice(0, 12).map(s => `<div class="check-item"><span>${esc(s.name)} <span class="muted">${esc(s.runtime)}</span></span><span class="badge ${s.state === 'Booted' ? 'badge-ok' : 'badge-info'}">${esc(s.state)}</span></div>`)
    ].join('');
    document.getElementById('env-devices-list').innerHTML = devicesHtml || '<div class="muted">No mobile devices or simulators connected.</div>';
  }

  async function copyText(text, toastMsg) {
    try {
      if (navigator.clipboard?.writeText) {
        await navigator.clipboard.writeText(text);
        showToast(toastMsg || 'Copied to clipboard');
        return;
      }
    } catch (_) { /* fallback */ }
    window.prompt('Copy text:', text);
  }

  document.getElementById('cta-open-runner')?.addEventListener('click', () => switchTab('runner'));
  document.getElementById('cta-check-env')?.addEventListener('click', () => switchTab('environment'));
  document.getElementById('overview-suite-search')?.addEventListener('input', renderOverviewSuites);
  document.getElementById('overview-class-search')?.addEventListener('input', renderOverviewClasses);
  document.getElementById('btn-refresh-catalog')?.addEventListener('click', () => {
    refreshCatalog({ silent: false }).catch(e => showToast(e.message));
  });
  document.getElementById('btn-refresh-sys')?.addEventListener('click', async () => {
    try {
      state.system = await apiGet('/api/system');
      renderHeader();
      renderOverview();
      renderEnvironment();
      showToast('Diagnostics refreshed');
    } catch (e) { showToast(e.message); }
  });
  document.getElementById('btn-copy-setup-prompt')?.addEventListener('click', () => {
    copyText(AI_SETUP_PROMPT, 'AI setup prompt copied');
  });

  Object.assign(D, { loadAll, refreshCatalog, renderHeader, renderOverview, renderEnvironment, copyText });
  D.startLogStream?.();
  loadAll().catch(e => {
    document.getElementById('host-summary').textContent = 'Error: ' + e.message;
  });
})();
