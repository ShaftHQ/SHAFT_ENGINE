(() => {
  const D = window.ShaftDash;
  const { state, apiGet, apiPost, esc, showToast, switchTab } = D;

  const AI_SETUP_PROMPT =
    'Audit this SHAFT workstation: verify JDK 25, Maven/Gradle wrappers, Allure CLI, Playwright browsers, and (if testing mobile) Android SDK/ADB (API <= 36 AVD) or macOS Xcode Simulators + Appium, then run `shaft-cli dashboard --self-test` to verify local readiness.';

  document.querySelectorAll('.nav-tab').forEach(btn => {
    btn.addEventListener('click', () => switchTab(btn.dataset.tab));
  });

  async function loadAll() {
    const [auth, ws, cfg, sys, cat, res, arch, tasks, sched, sec, guide, br] = await Promise.all([
      apiGet('/api/auth/status').catch(() => ({ authMode: state.authMode || 'loopback', teamMode: false, actor: 'unauthenticated', role: 'NONE' })),
      apiGet('/api/workspaces').catch(() => ({ activeId: null, workspaces: [] })),
      apiGet('/api/config').catch(() => null),
      apiGet('/api/system?fast=1'),
      apiGet('/api/catalog'),
      apiGet('/api/results'),
      apiGet('/api/results/archives').catch(() => ({ archives: [] })),
      apiGet('/api/tasks'),
      apiGet('/api/schedules').catch(() => ({ summary: {}, pipelines: [], recentActivity: [] })),
      apiGet('/api/secrets').catch(() => ({ keys: [], sessionTokens: [] })),
      apiGet('/api/setup/guide').catch(() => ({ availableActions: [], currentGuide: [] })),
      apiGet('/api/branches').catch(() => ({ branches: [] }))
    ]);
    state.authStatus = auth;
    state.workspaces = ws;
    state.config = cfg;
    state.system = sys;
    state.catalog = cat;
    state.catalogFetchedAt = Date.now();
    state.results = res;
    state.archives = arch.archives || [];
    state.archiveTrend = arch.trendSummary || null;
    state.schedules = sched;
    state.secrets = sec;
    state.setupGuide = guide;
    state.branches = br.branches || [];

    applyBrandConfig(cfg);
    renderWorkspacesHeader();
    renderAuthStatusPill();
    renderHeader();
    renderHealthBanner();
    renderOverview();
    renderEnvironment();
    renderSecrets();
    D.initRunnerPickers?.();
    D.renderBatchPicker?.();
    D.renderPipelines?.();
    await D.syncInitialHeadlessDefault?.();
    await D.updatePreview?.();
    D.renderArchiveOptions?.();
    D.renderResults?.();
    D.refreshIntelligence?.();
    D.refreshPropertiesStudio?.();
    D.renderLiveProgress?.(tasks.liveProgress || null);
    document.body.dataset.dashboardReady = 'true';

    const fullSys = await apiGet('/api/system');
    state.system = fullSys;
    renderHeader();
    renderHealthBanner();
    renderOverview();
    renderEnvironment();
    document.body.dataset.systemFullReady = 'true';
  }

  function renderHealthBanner() {
    const banner = document.getElementById('global-health-banner');
    if (!banner) return;
    const diags = (state.system?.diagnostics || []).filter(d => d.severity === 'error' || d.severity === 'warn');
    const badTokens = (state.secrets?.sessionTokens || []).filter(t => t.expired);
    const items = [
      ...diags.map(d => ({
        title: d.title || d.id,
        detail: d.detail || '',
        severity: d.severity || 'warn',
        fixAction: d.fixAction || '',
        fixCommand: d.fixCommand || '',
        fixLabel: d.fixLabel || 'Fix'
      })),
      ...badTokens.map(t => ({
        title: `Session Expired (${t.file})`,
        detail: `Field "${t.field}" needs a fresh token.`,
        severity: 'error',
        tab: 'environment',
        fixLabel: 'Update Token'
      }))
    ];
    if (items.length === 0) {
      banner.classList.add('hidden');
      banner.innerHTML = '';
      return;
    }
    const sig = items.map(i => `${i.title}:${i.severity}`).join('|');
    if (state.dismissedHealthSignature === sig) {
      banner.classList.add('hidden');
      return;
    }
    banner.classList.remove('hidden');
    const summaryHtml = items.slice(0, 4).map(it => {
      const badgeCls = it.severity === 'error' ? 'badge-err' : 'badge-warn';
      const btnHtml = it.fixAction
        ? `<button type="button" class="btn btn-primary btn-xs" data-banner-fix="${esc(it.fixAction)}">${esc(it.fixLabel)}</button>`
        : (it.fixCommand
          ? `<button type="button" class="btn btn-secondary btn-xs" data-banner-copy="${esc(it.fixCommand)}">${esc(it.fixLabel)}</button>`
          : `<button type="button" class="btn btn-secondary btn-xs" data-banner-tab="${esc(it.tab || 'environment')}">${esc(it.fixLabel)}</button>`);
      return `<div class="health-banner-item"><span class="badge ${badgeCls}">${esc(it.title)}</span> <span class="muted">${esc(it.detail)}</span> ${btnHtml}</div>`;
    }).join('');
    banner.innerHTML = `<div class="health-banner-items">${summaryHtml}</div>
      <div class="btn-group">
        <button type="button" id="btn-banner-open-env" class="btn btn-secondary btn-xs">Environment (${items.length})</button>
        <button type="button" id="btn-banner-dismiss" class="btn btn-secondary btn-xs">Dismiss</button>
      </div>`;
    banner.querySelectorAll('[data-banner-fix]').forEach(b => b.addEventListener('click', () => runSetupAction(b.dataset.bannerFix)));
    banner.querySelectorAll('[data-banner-copy]').forEach(b => b.addEventListener('click', () => copyText(b.dataset.bannerCopy, 'Fix command copied')));
    banner.querySelectorAll('[data-banner-tab]').forEach(b => b.addEventListener('click', () => switchTab(b.dataset.bannerTab)));
    document.getElementById('btn-banner-open-env')?.addEventListener('click', () => switchTab('environment'));
    document.getElementById('btn-banner-dismiss')?.addEventListener('click', () => {
      state.dismissedHealthSignature = sig;
      banner.classList.add('hidden');
    });
  }

  function applyBrandConfig(cfg) {
    if (!cfg) return;
    const brand = cfg.brand || {};
    const accent = brand.accentColor;
    if (accent && /^#[0-9A-Fa-f]{6}$/.test(accent)) {
      document.documentElement.style.setProperty('--shaft-accent', accent);
      document.documentElement.style.setProperty('--shaft-accent-hover', accent);
    }
    const titleEl = document.getElementById('brand-project-name');
    if (titleEl && cfg.project?.name) {
      titleEl.textContent = `${cfg.project.name} · Execution Dashboard`;
    }
    const logoImg = document.getElementById('brand-logo-img');
    const logoDef = document.getElementById('brand-logo-default');
    if (logoImg && logoDef) {
      if (brand.hasLogo) {
        logoImg.src = '/api/brand/logo';
        logoImg.classList.remove('hidden');
        logoDef.classList.add('hidden');
      } else {
        logoImg.classList.add('hidden');
        logoDef.classList.remove('hidden');
      }
    }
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
      showToast(`Catalog refreshed (${cat.totalSuites} suites, ${cat.totalFeatures || 0} features, ${cat.totalTestClasses} classes)`);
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
      `Discovered ${cat.totalSuites || 0} suites, ${cat.totalFeatures || 0} features, ${cat.totalTestClasses || 0} classes, and ${cat.totalTestMethods || 0} methods.`;

    document.getElementById('overview-kpis').innerHTML = `
      <div class="kpi-card">
        <div class="kpi-label">Workstation Readiness</div>
        <div class="kpi-value">${sum.ready} / ${sum.applicable} Ready</div>
        <div class="kpi-sub">${esc((sys.host?.osFamily || '').toUpperCase())} (${esc(sys.host?.arch || '')}) · ${readinessPct}% verified</div>
        <div class="progress-track"><div class="progress-fill" style="width:${readinessPct}%"></div></div>
      </div>
      <div class="kpi-card">
        <div class="kpi-label">Suites, Features &amp; Classes</div>
        <div class="kpi-value">${cat.totalSuites || 0} Suites · ${cat.totalTestClasses || 0} Classes</div>
        <div class="kpi-sub">${cat.totalTestMethods || 0} methods · ${cat.totalFeatures || 0} features · ${cat.totalGroups || 0} groups</div>
      </div>
      <div class="kpi-card">
        <div class="kpi-label">Property Profiles</div>
        <div class="kpi-value">${cat.totalProfiles || 0} Profiles</div>
        <div class="kpi-sub">${(cat.propertyFiles || []).length} root .properties · Build: ${esc((cat.buildTool || 'none').toUpperCase())}</div>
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
    const features = (state.catalog?.features || []).filter(f =>
      !q || (f.name || '').toLowerCase().includes(q) || (f.featurePath || '').toLowerCase().includes(q));

    const suiteRows = suites.map(s => `
      <tr>
        <td><strong>${esc(s.name)}</strong> <span class="badge badge-info">Suite</span></td>
        <td><code>${esc(s.suitePath)}</code></td>
        <td>${s.estimatedTests || 0}</td>
        <td><button class="btn btn-secondary btn-xs" data-cfg-suite="${esc(s.suitePath)}">Configure</button></td>
      </tr>
    `);
    const featureRows = features.map(f => `
      <tr>
        <td><strong>${esc(f.name)}</strong> <span class="badge badge-ok">Feature</span></td>
        <td><code>${esc(f.featurePath)}</code></td>
        <td>${(f.scenarios || []).length}</td>
        <td><button class="btn btn-secondary btn-xs" data-cfg-feature="${esc(f.featurePath)}">Configure</button></td>
      </tr>
    `);

    document.getElementById('overview-suites-body').innerHTML = [...suiteRows, ...featureRows].join('')
      || '<tr><td colspan="4" class="muted">No TestNG suite XMLs or Cucumber .feature files found under src/test/resources/.</td></tr>';

    document.querySelectorAll('[data-cfg-suite]').forEach(btn => {
      btn.addEventListener('click', () => {
        D.selectRunnerScope?.('suite', btn.dataset.cfgSuite);
        switchTab('runner');
      });
    });
    document.querySelectorAll('[data-cfg-feature]').forEach(btn => {
      btn.addEventListener('click', () => {
        D.selectRunnerScope?.('feature', btn.dataset.cfgFeature);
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

    const stacks = (sys.detectedStacks || []).join(', ') || 'web';
    document.getElementById('env-host-banner').innerHTML =
      `<strong>${esc(host.osName || 'Host')} (${esc(host.arch || '')}):</strong> JVM ${esc(host.currentJvmVersion || '')} · `
      + `Build: <code>${esc((host.buildTool || 'none').toUpperCase())}</code> · Detected stacks: <code>${esc(stacks)}</code>`;

    const summaryEl = document.getElementById('setup-readiness-summary');
    const applicableChecks = checks.filter(c => c.applicable !== false);
    const okCount = applicableChecks.filter(c => c.status === 'ok').length;
    if (summaryEl) {
      summaryEl.classList.remove('hidden');
      summaryEl.innerHTML = `<strong>Toolchain Readiness:</strong> ${okCount}/${applicableChecks.length} applicable checks passing · `
        + `${missingCount === 0 ? 'All required workstation dependencies ready.' : `${missingCount} item(s) need attention.`}`;
    }

    document.getElementById('runtime-telemetry').innerHTML = `
      <div class="telemetry-box"><div class="t-title">Repository Root</div><div><code>${esc(host.repoRoot || '')}</code></div></div>
      <div class="telemetry-box"><div class="t-title">Appium (:4723)</div><div>${esc(rt.appium?.message || 'Idle')}</div></div>
      <div class="telemetry-box"><div class="t-title">ADB Devices / AVDs</div><div>${(rt.adbDevices || []).length} device(s) · ${(rt.avds || []).length} AVD(s)</div></div>
      <div class="telemetry-box"><div class="t-title">iOS Simulators</div><div>${(rt.simulators || []).length} available</div></div>
    `;

    renderSetupActions(host.osFamily, sys.detectedStacks || []);

    const visibleChecks = applicableChecks;
    document.getElementById('setup-checks-list').innerHTML = visibleChecks.map(c => {
      const cls = c.status === 'ok' ? 'badge-ok' : (c.status === 'warn' ? 'badge-warn' : (c.status === 'info' ? 'badge-info' : 'badge-err'));
      const lbl = c.status === 'ok' ? 'Ready' : (c.status === 'warn' ? 'Attention' : (c.status === 'info' ? 'Optional' : 'Missing'));
      const actionBtn = c.fixAction
        ? `<button class="btn btn-primary btn-xs" data-fix-action="${esc(c.fixAction)}">${esc(c.fixLabel || 'Fix')}</button>`
        : '';
      const fixBtn = c.fixCommand
        ? `<button class="btn btn-secondary btn-xs" data-copy-fix="${esc(c.fixCommand)}">Copy Fix</button>`
        : '';
      return `<div class="check-item">
        <div>
          <div class="check-item-title">${esc(c.label)}</div>
          <div class="check-item-detail">${esc(c.detail)}</div>
          ${c.hint ? `<div class="check-item-hint">${esc(c.hint)}</div>` : ''}
        </div>
        <div class="btn-group">${actionBtn}${fixBtn}<span class="badge ${cls}">${lbl}</span></div>
      </div>`;
    }).join('');

    document.querySelectorAll('[data-fix-action]').forEach(btn => {
      btn.addEventListener('click', () => runSetupAction(btn.dataset.fixAction));
    });
    document.querySelectorAll('[data-copy-fix]').forEach(btn => {
      btn.addEventListener('click', () => copyText(btn.dataset.copyFix, 'Fix command copied'));
    });

    const guideEl = document.getElementById('os-guide-steps');
    if (guideEl) {
      const steps = state.setupGuide?.currentGuide || [];
      guideEl.innerHTML = steps.map(st => `
        <div class="check-item">
          <div>
            <div class="check-item-title">${esc(st.title || st.id)}</div>
            <code>${esc(st.command || '')}</code>
          </div>
          ${st.command ? `<button type="button" class="btn btn-secondary btn-xs" data-copy-fix="${esc(st.command)}">Copy</button>` : ''}
        </div>`).join('') || '<div class="muted">No OS-specific setup commands needed.</div>';
      guideEl.querySelectorAll('[data-copy-fix]').forEach(btn => {
        btn.addEventListener('click', () => copyText(btn.dataset.copyFix, 'Command copied'));
      });
    }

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

  function renderSetupActions(osFamily, stacks) {
    const wrap = document.getElementById('setup-remediation-actions');
    if (!wrap) return;
    const isMobile = stacks.includes('android') || stacks.includes('ios') || stacks.includes('mobile');
    const buttons = [
      { action: 'install-playwright', label: 'Install Playwright Browsers' },
      ...(isMobile ? [
        { action: 'install-appium', label: 'Install Appium' },
        { action: 'install-appium-drivers', label: 'Install Appium Drivers' },
        { action: 'start-appium', label: 'Start Appium' },
        { action: 'stop-appium', label: 'Stop Appium' },
        { action: 'create-default-avd', label: 'Create API <= 36 AVD' },
        { action: 'boot-emulator', label: 'Boot Android AVD (API <= 36)' },
        { action: 'kill-emulator', label: 'Kill Android Emulator' },
        { action: 'device-reset', label: 'Reset Mobile Runtime' }
      ] : []),
      ...(isMobile && osFamily === 'macos' ? [
        { action: 'xcode-first-launch', label: 'Xcode First Launch' },
        { action: 'download-ios-runtime', label: 'Download iOS Runtime' },
        { action: 'boot-simulator', label: 'Boot iOS Simulator' },
        { action: 'shutdown-simulator', label: 'Shutdown Simulators' }
      ] : [])
    ];
    wrap.innerHTML = buttons.map(b =>
      `<button type="button" class="btn btn-secondary btn-xs" data-setup-action="${esc(b.action)}">${esc(b.label)}</button>`
    ).join('');
    wrap.querySelectorAll('[data-setup-action]').forEach(btn => {
      btn.addEventListener('click', () => runSetupAction(btn.dataset.setupAction));
    });
  }

  async function runSetupAction(action) {
    try {
      const res = await D.withActivity?.(`Running ${action}...`, () => apiPost('/api/setup/action', { action }));
      showToast(res.message || `Started ${action}`);
      D.pollLiveProgress?.();
      switchTab('monitor');
    } catch (e) {
      showToast('Setup error: ' + e.message);
    }
  }

  function renderSecrets() {
    const sec = state.secrets || { keys: [], sessionTokens: [] };
    const keysEl = document.getElementById('secrets-status-list');
    if (keysEl) {
      keysEl.innerHTML = (sec.keys || []).map(k => `
        <div class="check-item">
          <div>
            <strong>${esc(k.key)}</strong>
            ${k.hint ? `<span class="muted"> · ${esc(k.hint)}</span>` : ''}
          </div>
          <span class="badge ${k.configured ? 'badge-ok' : 'badge-warn'}">${k.configured ? `Configured (${esc(k.source)})` : 'Unset'}</span>
        </div>
      `).join('') || '<div class="muted">No keys discovered yet in secrets.properties or .example templates.</div>';
    }
    const tokEl = document.getElementById('session-tokens-list');
    if (tokEl) {
      tokEl.innerHTML = (sec.sessionTokens || []).map(t => `
        <div class="check-item">
          <div><strong>Session JWT:</strong> <code>${esc(t.file)}</code> (${esc(t.field)})</div>
          <span class="badge ${t.expired ? 'badge-err' : 'badge-ok'}">${t.expired ? 'Expired' : `${t.remainingMinutes} min remaining`}</span>
        </div>
      `).join('');
    }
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
      state.system = await D.withActivity?.('Refreshing system diagnostics...', () => apiGet('/api/system'));
      renderHeader();
      renderHealthBanner();
      renderOverview();
      renderEnvironment();
      showToast('Diagnostics refreshed');
    } catch (e) { showToast(e.message); }
  });
  document.getElementById('btn-auto-prepare')?.addEventListener('click', () => runSetupAction('auto-prepare'));
  document.getElementById('btn-copy-setup-prompt')?.addEventListener('click', () => {
    copyText(AI_SETUP_PROMPT, 'AI setup prompt copied');
  });
  document.getElementById('btn-refresh-secrets')?.addEventListener('click', async () => {
    try {
      state.secrets = await apiGet('/api/secrets');
      renderSecrets();
      renderHealthBanner();
      showToast('Secrets status refreshed');
    } catch (e) { showToast(e.message); }
  });
  document.getElementById('btn-save-secret')?.addEventListener('click', async () => {
    const key = (document.getElementById('secret-key-input')?.value || '').trim();
    const valInput = document.getElementById('secret-val-input');
    const val = valInput?.value || '';
    if (!key) {
      showToast('Enter a secret key name');
      return;
    }
    try {
      await apiPost('/api/secrets', { [key]: val });
      if (valInput) valInput.value = '';
      state.secrets = await apiGet('/api/secrets');
      renderSecrets();
      renderHealthBanner();
      showToast(`Updated ${key} safely (0600)`);
    } catch (e) {
      showToast('Secrets error: ' + e.message);
    }
  });
  document.getElementById('btn-save-session')?.addEventListener('click', async () => {
    const sessionFile = (document.getElementById('session-file-input')?.value || '').trim();
    const valInput = document.getElementById('session-val-input');
    const sessionToken = (valInput?.value || '').trim();
    if (!sessionFile || !sessionToken) {
      showToast('Enter both a session JSON path and token');
      return;
    }
    try {
      const res = await apiPost('/api/secrets', { sessionFile, sessionToken });
      if (valInput) valInput.value = '';
      state.secrets = await apiGet('/api/secrets');
      renderSecrets();
      renderHealthBanner();
      showToast(`Updated ${res.sessionFile || sessionFile} (0600)`);
    } catch (e) {
      showToast('Session update error: ' + e.message);
    }
  });

  function renderWorkspacesHeader() {
    const sel = document.getElementById('workspace-select');
    if (!sel) return;
    const wsList = state.workspaces?.workspaces || [];
    const activeId = state.workspaces?.activeId || '';
    sel.innerHTML = wsList.map(w =>
      `<option value="${esc(w.id)}" ${w.id === activeId ? 'selected' : ''}>${esc(w.name)}</option>`
    ).join('') || '<option value="">Default Workspace</option>';
  }

  function renderAuthStatusPill() {
    const pill = document.getElementById('pill-auth');
    if (!pill) return;
    const auth = state.authStatus || { authMode: state.authMode || 'loopback', role: 'ADMIN', actor: 'local-operator' };
    if (!auth.teamMode) {
      pill.className = 'status-pill pill-ok pill-btn';
      pill.textContent = 'Auth: Loopback';
      return;
    }
    const ok = auth.role && auth.role !== 'NONE';
    pill.className = 'status-pill pill-btn ' + (ok ? 'pill-info' : 'pill-warn');
    pill.textContent = ok ? `${auth.actor} (${auth.role})` : `Sign In (${auth.authMode})`;
  }

  function openWorkspacesModal() {
    const wsList = state.workspaces?.workspaces || [];
    const rows = wsList.map(w => `
      <div class="check-item">
        <div>
          <strong>${esc(w.name)}</strong> ${w.active ? '<span class="badge badge-ok">Active</span>' : ''}
          <div class="check-item-detail"><code>${esc(w.path)}</code></div>
        </div>
        <div class="btn-group">
          ${w.active ? '' : `<button type="button" class="btn btn-primary btn-xs" data-ws-switch="${esc(w.id)}">Switch</button>`}
          ${w.active ? '' : `<button type="button" class="btn btn-danger btn-xs" data-ws-remove="${esc(w.id)}">Remove</button>`}
        </div>
      </div>
    `).join('') || '<div class="muted">No workspaces registered.</div>';

    D.openModal('Multi-Workspace Switcher', `
      <div class="check-list" style="margin-bottom:14px;">${rows}</div>
      <div class="form-row-2">
        <label class="field"><span>Repository Directory Path</span><input id="ws-reg-path" type="text" placeholder="/path/to/shaft-repo"></label>
        <label class="field"><span>Display Name (Optional)</span><input id="ws-reg-name" type="text" placeholder="My SHAFT Suite"></label>
      </div>
      <label class="checkbox-inline" style="margin:8px 0;">
        <input id="ws-reg-confirmed" type="checkbox">
        <span>Explicitly confirm directory without pom.xml / build.gradle</span>
      </label>
      <div class="right-actions">
        <button type="button" id="btn-ws-register" class="btn btn-primary btn-sm">Register Workspace</button>
      </div>
    `);

    document.querySelectorAll('[data-ws-switch]').forEach(btn => {
      btn.addEventListener('click', () => switchWorkspace(btn.dataset.wsSwitch));
    });
    document.querySelectorAll('[data-ws-remove]').forEach(btn => {
      btn.addEventListener('click', async () => {
        try {
          await apiPost('/api/workspaces/remove', { id: btn.dataset.wsRemove });
          state.workspaces = await apiGet('/api/workspaces');
          openWorkspacesModal();
          renderWorkspacesHeader();
          showToast('Workspace removed');
        } catch (e) { showToast(e.message); }
      });
    });
    document.getElementById('btn-ws-register')?.addEventListener('click', async () => {
      try {
        await apiPost('/api/workspaces/register', {
          path: document.getElementById('ws-reg-path')?.value || '',
          name: document.getElementById('ws-reg-name')?.value || '',
          confirmed: Boolean(document.getElementById('ws-reg-confirmed')?.checked)
        });
        state.workspaces = await apiGet('/api/workspaces');
        openWorkspacesModal();
        renderWorkspacesHeader();
        showToast('Workspace registered');
      } catch (e) { showToast(e.message); }
    });
  }

  async function switchWorkspace(idOrPath) {
    try {
      const res = await apiPost('/api/workspaces/switch', { id: idOrPath });
      D.closeModal?.();
      showToast(`Switched workspace in ${res.switchMs || 0}ms`);
      await loadAll();
    } catch (e) {
      showToast('Workspace switch failed: ' + e.message);
    }
  }

  function openAuthModal() {
    const mode = state.authMode || 'loopback';
    const auth = state.authStatus || {};
    D.openModal('Team Server Authentication Status', `
      <div class="info-banner">
        Mode: <strong>${esc(mode)}</strong> · Actor: <strong>${esc(auth.actor || 'anonymous')}</strong> · Role: <strong>${esc(auth.role || 'NONE')}</strong>
      </div>
      ${mode === 'basic' ? `
        <div class="form-row-2">
          <label class="field"><span>Username</span><input id="auth-basic-user" type="text"></label>
          <label class="field"><span>Password</span><input id="auth-basic-pass" type="password" autocomplete="off"></label>
        </div>
        <div class="right-actions" style="margin-top:10px;">
          <button type="button" id="btn-auth-save-basic" class="btn btn-primary btn-sm">Sign In (Basic)</button>
        </div>
      ` : (mode === 'loopback' ? '<p class="muted">Running in local loopback-only mode (127.0.0.1).</p>' : `
        <label class="field"><span>Bearer / OIDC JWT Token</span><input id="auth-bearer-input" type="password" autocomplete="off" placeholder="Paste token..."></label>
        <div class="right-actions" style="margin-top:10px;">
          <button type="button" id="btn-auth-clear" class="btn btn-secondary btn-sm">Clear Credentials</button>
          <button type="button" id="btn-auth-save-token" class="btn btn-primary btn-sm">Save Session Token</button>
        </div>
      `)}
    `);
    document.getElementById('btn-auth-save-token')?.addEventListener('click', async () => {
      const val = (document.getElementById('auth-bearer-input')?.value || '').trim();
      if (!val) return;
      state.authHeader = `Bearer ${val}`;
      sessionStorage.setItem('shaftDashAuth', state.authHeader);
      D.closeModal?.();
      await loadAll();
    });
    document.getElementById('btn-auth-save-basic')?.addEventListener('click', async () => {
      const u = document.getElementById('auth-basic-user')?.value || '';
      const p = document.getElementById('auth-basic-pass')?.value || '';
      state.authHeader = 'Basic ' + btoa(`${u}:${p}`);
      sessionStorage.setItem('shaftDashAuth', state.authHeader);
      D.closeModal?.();
      await loadAll();
    });
    document.getElementById('btn-auth-clear')?.addEventListener('click', async () => {
      state.authHeader = '';
      sessionStorage.removeItem('shaftDashAuth');
      D.closeModal?.();
      renderAuthStatusPill();
    });
  }

  async function refreshAuditLog() {
    const container = document.getElementById('audit-log-content');
    if (!container) return;
    try {
      const res = await apiGet('/api/audit?limit=100');
      const entries = res.entries || [];
      if (!entries.length) {
        container.innerHTML = '<div class="muted">No audit events recorded yet.</div>';
        return;
      }
      container.innerHTML = `<table class="data-table">
        <thead><tr><th>Timestamp</th><th>Actor</th><th>Role</th><th>Action</th><th>Status</th><th>Decision</th></tr></thead>
        <tbody>${entries.map(e => `<tr>
          <td><code>${esc(e.timestamp)}</code></td>
          <td>${esc(e.actor)}</td>
          <td><span class="badge badge-info">${esc(e.role)}</span></td>
          <td><code>${esc(e.action)}</code></td>
          <td>${esc(e.status)}</td>
          <td><span class="badge ${e.decision === 'ALLOW' ? 'badge-ok' : 'badge-err'}">${esc(e.decision)}</span></td>
        </tr>`).join('')}</tbody>
      </table>`;
    } catch (e) {
      container.innerHTML = `<div class="warn-box">${esc(e.message)}</div>`;
    }
  }

  document.getElementById('workspace-select')?.addEventListener('change', e => {
    if (e.target.value) switchWorkspace(e.target.value);
  });
  document.getElementById('btn-manage-workspaces')?.addEventListener('click', openWorkspacesModal);
  document.getElementById('pill-auth')?.addEventListener('click', openAuthModal);
  document.getElementById('btn-refresh-audit')?.addEventListener('click', refreshAuditLog);

  let lastFocusSyncMs = 0;

  async function syncFastState() {
    if (document.visibilityState !== 'visible') return;
    try {
      const [sys, tasks, sec] = await Promise.all([
        apiGet('/api/system?fast=1').catch(() => null),
        apiGet('/api/runner/progress').catch(() => null),
        apiGet('/api/secrets').catch(() => null)
      ]);
      if (sys) {
        state.system = sys;
        renderHeader();
        renderEnvironment();
      }
      if (tasks) D.renderLiveProgress?.(tasks);
      if (sec) {
        state.secrets = sec;
        renderSecrets();
      }
      renderHealthBanner();
      const syncPill = document.getElementById('pill-auto-sync');
      if (syncPill) {
        syncPill.textContent = 'Live';
        syncPill.className = 'status-pill pill-ok';
      }
    } catch (_) { /* ignore */ }
  }

  document.addEventListener('visibilitychange', () => {
    const syncPill = document.getElementById('pill-auto-sync');
    if (syncPill && document.visibilityState !== 'visible') {
      syncPill.textContent = 'Paused';
      syncPill.className = 'status-pill pill-neutral';
    } else if (document.visibilityState === 'visible') {
      syncFastState();
    }
  });

  window.addEventListener('focus', () => {
    const now = Date.now();
    if (now - lastFocusSyncMs >= 3000) {
      lastFocusSyncMs = now;
      syncFastState();
    }
  });

  // 5s fast state sync + 15s catalog/schedule cadence
  setInterval(syncFastState, 5000);
  setInterval(() => {
    if (document.visibilityState !== 'visible') return;
    D.refreshSchedules?.().catch(() => {});
  }, 15000);

  Object.assign(D, { loadAll, refreshCatalog, renderHeader, renderHealthBanner, renderOverview, renderEnvironment, renderSecrets, triggerSetupAction: runSetupAction, copyText, openAuthModal, openWorkspacesModal, refreshAuditLog });
  D.startLogStream?.();
  loadAll().catch(e => {
    document.getElementById('host-summary').textContent = 'Error: ' + e.message;
  });
})();
