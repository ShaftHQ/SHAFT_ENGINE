(() => {
  const D = window.ShaftDash;
  const { state, apiGet, apiPost, esc, showToast, openModal } = D;

  let activeIntelTab = 'flakes';

  async function refreshIntelligence() {
    const archive = encodeURIComponent(state.selectedArchive || '');
    const win = Number(document.getElementById('intel-window')?.value || 10);
    const thr = Number(document.getElementById('intel-threshold')?.value || 3);
    try {
      const data = await apiGet(`/api/results/analytics?archive=${archive}&window=${win}&threshold=${thr}`);
      state.analytics = data;
      renderIntelligence();
    } catch (e) {
      const box = document.getElementById('intel-content');
      if (box) box.innerHTML = `<div class="warn-box">Unable to load Failure Intelligence: ${esc(e.message)}</div>`;
    }
  }

  function renderIntelligence() {
    const data = state.analytics;
    const summaryEl = document.getElementById('intel-kpis');
    const contentEl = document.getElementById('intel-content');
    if (!summaryEl || !contentEl || !data) return;

    const flakes = data.flakes || { rows: [] };
    const clusters = data.errorClusters || { clusters: [] };
    const tags = data.smartTags || { rows: [] };
    const mutes = data.mutes || { entries: [] };
    const heal = data.healInsights || { insights: [], statusCounts: [] };

    const flakyCount = (flakes.rows || []).filter(r => r.retryHidden || r.transitionAssessment === 'transitions').length;
    const recoveredCount = (heal.insights || []).filter(i => i.canProposeSourcePatch).length;

    summaryEl.innerHTML = `
      <div class="kpi-card"><div class="kpi-label">Flaky / Retry-Hidden</div><div class="kpi-value">${flakyCount}</div><div class="kpi-sub">${(flakes.rows || []).length} tracked test(s)</div></div>
      <div class="kpi-card"><div class="kpi-label">Error Clusters</div><div class="kpi-value">${clusters.clusterCount || 0}</div><div class="kpi-sub">${clusters.impactedTestCount || 0} impacted failure(s)</div></div>
      <div class="kpi-card"><div class="kpi-label">Local Mutes</div><div class="kpi-value">${(mutes.entries || []).length}</div><div class="kpi-sub">Surefire unchanged</div></div>
      <div class="kpi-card"><div class="kpi-label">Heal Insights</div><div class="kpi-value">${heal.totalReports || 0}</div><div class="kpi-sub">${recoveredCount} reviewable diff(s)</div></div>
    `;

    document.querySelectorAll('[data-intel-tab]').forEach(btn => {
      btn.classList.toggle('active', btn.dataset.intelTab === activeIntelTab);
    });

    if (activeIntelTab === 'flakes') renderFlakesAndTags(contentEl, flakes, tags);
    else if (activeIntelTab === 'clusters') renderClusters(contentEl, clusters, data.doctorLabels || {});
    else if (activeIntelTab === 'mutes') renderMutes(contentEl, mutes);
    else if (activeIntelTab === 'heal') renderHealInsights(contentEl, heal);
  }

  function renderFlakesAndTags(container, flakes, smartTags) {
    const tagById = new Map((smartTags.rows || []).map(r => [r.historyId, r]));
    const rows = flakes.rows || [];
    if (!rows.length) {
      container.innerHTML = `<div class="info-banner">${esc(flakes.emptyMessage || 'No flake history yet.')}</div>`;
      return;
    }
    container.innerHTML = `
      <div class="table-wrap">
        <table class="data-table">
          <thead><tr><th>Test</th><th>Retry-Hidden</th><th>Cross-Run Transitions</th><th>Smart Tags</th><th>Launches</th><th>Action</th></tr></thead>
          <tbody>
            ${rows.map(r => {
              const st = tagById.get(r.historyId);
              const tagBadges = (st?.tags || []).map(t => `<span class="badge badge-info">${esc(t)}</span>`).join(' ') || '<span class="muted">-</span>';
              const transBadge = r.transitionAssessment === 'transitions' ? 'badge-err'
                : (r.transitionAssessment === 'always-failing' ? 'badge-warn'
                : (r.transitionAssessment === 'always-passing' ? 'badge-ok' : 'badge-info'));
              const countLabel = r.transitionCount === null || r.transitionCount === undefined ? 'unknown' : `${r.transitionCount} flip(s)`;
              return `<tr>
                <td><strong>${esc(r.name || r.historyId)}</strong><div class="muted">${esc(r.fullName || '')}</div></td>
                <td>${r.retryHidden ? '<span class="badge badge-warn">retry-hidden</span>' : '<span class="muted">no</span>'}</td>
                <td><span class="badge ${transBadge}">${esc(r.transitionAssessment)}</span> <span class="muted">(${esc(countLabel)})</span></td>
                <td>${tagBadges}</td>
                <td>${r.launchCount}</td>
                <td><button type="button" class="btn btn-secondary btn-xs" data-quick-mute="${esc(r.fullName || r.name || r.historyId)}">Mute</button></td>
              </tr>`;
            }).join('')}
          </tbody>
        </table>
      </div>
    `;
    container.querySelectorAll('[data-quick-mute]').forEach(btn => {
      btn.addEventListener('click', () => openMutePrompt(btn.dataset.quickMute));
    });
  }

  function renderClusters(container, clusters, doctorLabels) {
    const list = clusters.clusters || [];
    if (!list.length) {
      container.innerHTML = `<div class="info-banner">${esc(clusters.emptyMessage || 'No failure clusters in current results.')}</div>`;
      return;
    }
    const labelsMap = doctorLabels.labels || {};
    const suggestions = doctorLabels.suggestions || {};
    const cats = doctorLabels.categories || ['PRODUCT', 'TEST', 'ENVIRONMENT', 'LOCATOR', 'TIMING'];

    container.innerHTML = list.map((c, idx) => {
      const saved = labelsMap[c.signatureKey];
      const sug = suggestions[c.signatureKey];
      const currentAlias = saved?.displayAlias || sug?.displayAlias || '';
      const testsHtml = (c.impactedTests || []).map(t =>
        `<li><code>${esc(t.name || t.historyId)}</code> <span class="badge badge-err">${esc(t.status)}</span></li>`
      ).join('');
      return `<div class="check-item" style="flex-direction:column;align-items:stretch;">
        <div style="display:flex;justify-content:space-between;gap:10px;flex-wrap:wrap;align-items:center;">
          <div>
            <strong>${esc(c.displayError)}</strong>
            <div class="muted">Signature: <code>${esc(c.signatureKey)}</code> · Impacted: <strong>${c.impactedCount}</strong></div>
          </div>
          <div class="btn-group">
            ${currentAlias ? `<span class="badge badge-ok">Confirmed: ${esc(currentAlias)}</span>` : '<span class="badge badge-warn">Unlabeled</span>'}
            <select id="cluster-cat-${idx}" class="input-sm" aria-label="Doctor cause category">
              ${cats.map(cat => `<option value="${esc(cat)}" ${cat === currentAlias ? 'selected' : ''}>${esc(cat)}</option>`).join('')}
            </select>
            <button type="button" class="btn btn-primary btn-xs" data-confirm-cluster="${idx}">Confirm Cause</button>
          </div>
        </div>
        <ul style="margin:6px 0 0 18px;padding:0;font-size:12px;">${testsHtml}</ul>
      </div>`;
    }).join('');

    container.querySelectorAll('[data-confirm-cluster]').forEach(btn => {
      btn.addEventListener('click', async () => {
        const idx = Number(btn.dataset.confirmCluster);
        const cluster = list[idx];
        const cause = document.getElementById(`cluster-cat-${idx}`)?.value || 'TEST';
        try {
          await apiPost('/api/results/labels', { signature: cluster.signatureKey, cause });
          showToast(`Confirmed ${cause} for cluster`);
          await refreshIntelligence();
        } catch (e) { showToast(e.message); }
      });
    });
  }

  function renderMutes(container, mutes) {
    const entries = mutes.entries || [];
    container.innerHTML = `
      <div class="form-row-3" style="margin-bottom:10px;">
        <label class="field"><span>Test ID</span><input id="mute-test-id" type="text" placeholder="com.example.ShopTest#checkoutTest"></label>
        <label class="field"><span>Mute Reason</span><input id="mute-reason" type="text" placeholder="Known upstream flakiness (#123)"></label>
        <div class="field" style="justify-content:flex-end;">
          <button type="button" id="btn-add-mute" class="btn btn-primary btn-sm">Add Local Mute</button>
        </div>
      </div>
      ${entries.length ? `<div class="table-wrap"><table class="data-table">
        <thead><tr><th>Test ID</th><th>Reason</th><th>Pass Streak</th><th>Status</th><th>Action</th></tr></thead>
        <tbody>${entries.map(m => `<tr>
          <td><code>${esc(m.testId)}</code></td>
          <td>${esc(m.reason)}</td>
          <td>${m.consecutivePasses}/${m.recoverAfterPasses}</td>
          <td><span class="badge badge-warn">${esc(m.status)}</span></td>
          <td><button type="button" class="btn btn-secondary btn-xs" data-unmute-id="${esc(m.testId)}">Unmute</button></td>
        </tr>`).join('')}</tbody>
      </table></div>` : `<div class="info-banner">${esc(mutes.emptyMessage || 'No locally muted tests.')}</div>`}
    `;

    document.getElementById('btn-add-mute')?.addEventListener('click', async () => {
      const testId = (document.getElementById('mute-test-id')?.value || '').trim();
      const reason = (document.getElementById('mute-reason')?.value || '').trim();
      try {
        await apiPost('/api/results/mutes', { action: 'mute', testId, reason, recoverAfterPasses: 3 });
        showToast(`Muted ${testId}`);
        await refreshIntelligence();
      } catch (e) { showToast(e.message); }
    });
    container.querySelectorAll('[data-unmute-id]').forEach(btn => {
      btn.addEventListener('click', async () => {
        try {
          await apiPost('/api/results/mutes', { action: 'unmute', testId: btn.dataset.unmuteId });
          showToast(`Unmuted ${btn.dataset.unmuteId}`);
          await refreshIntelligence();
        } catch (e) { showToast(e.message); }
      });
    });
  }

  function renderHealInsights(container, heal) {
    const insights = heal.insights || [];
    const countsHtml = (heal.statusCounts || []).filter(s => s.count > 0)
      .map(s => `<span class="badge badge-info">${esc(s.status)}: ${s.count}</span>`).join(' ');
    if (!insights.length) {
      container.innerHTML = `<div class="info-banner">${esc(heal.emptyMessage || 'No SHAFT Heal reports found.')}</div>`;
      return;
    }
    container.innerHTML = `
      <div class="readiness-strip">${countsHtml} <span class="badge badge-ok">Read-Only Review (src/ untouched)</span></div>
      <div class="table-wrap"><table class="data-table">
        <thead><tr><th>Attempt</th><th>Decision</th><th>Original → Proposed</th><th>Outcome</th><th>Review</th></tr></thead>
        <tbody>${insights.map((i, idx) => {
          const cls = i.status === 'RECOVERED' ? 'badge-ok' : (i.status === 'AMBIGUOUS' ? 'badge-warn' : 'badge-err');
          const actionBtn = i.canProposeSourcePatch
            ? `<button type="button" class="btn btn-primary btn-xs" data-heal-diff="${idx}">${esc(i.primaryActionLabel || 'Review Diff')}</button>`
            : '<span class="muted">NONE</span>';
          return `<tr>
            <td><code>${esc(i.attemptId)}</code></td>
            <td><span class="badge ${cls}">${esc(i.status)}</span> <span class="muted">${Math.round((i.confidence || 0) * 100)}%</span></td>
            <td><code>${esc(i.originalLocator)}</code> → <code>${esc(i.proposedLocator || '-')}</code></td>
            <td>${esc(i.actionOutcome)}</td>
            <td>${actionBtn}</td>
          </tr>`;
        }).join('')}</tbody>
      </table></div>
    `;
    container.querySelectorAll('[data-heal-diff]').forEach(btn => {
      btn.addEventListener('click', () => openHealDiffDrawer(insights[Number(btn.dataset.healDiff)]));
    });
  }

  function openHealDiffDrawer(insight) {
    if (!insight) return;
    openModal(`Heal Review Diff — ${insight.attemptId}`, `
      <div class="info-banner"><strong>Read-Only Review:</strong> SHAFT Dashboard never auto-edits files under <code>src/</code>. Copy this diff to apply manually after review.</div>
      <p><strong>Status:</strong> ${esc(insight.status)} · <strong>Outcome:</strong> ${esc(insight.actionOutcome)} · <strong>Verification:</strong> ${esc(insight.postActionVerification || 'n/a')}</p>
      <pre class="code-box" id="heal-diff-pre">${esc(insight.reviewDiff || 'No diff available.')}</pre>
      <div class="right-actions" style="margin-top:12px;">
        <button type="button" id="btn-copy-heal-diff" class="btn btn-primary btn-sm">Copy Review Diff</button>
      </div>
    `);
    document.getElementById('btn-copy-heal-diff')?.addEventListener('click', () => {
      D.copyText?.(insight.reviewDiff || '', 'Heal diff copied to clipboard');
    });
  }

  function openMutePrompt(testId) {
    activeIntelTab = 'mutes';
    renderIntelligence();
    const idInput = document.getElementById('mute-test-id');
    if (idInput) idInput.value = testId;
    document.getElementById('mute-reason')?.focus();
  }

  document.querySelectorAll('[data-intel-tab]').forEach(btn => {
    btn.addEventListener('click', () => {
      activeIntelTab = btn.dataset.intelTab;
      renderIntelligence();
    });
  });
  document.getElementById('btn-refresh-intel')?.addEventListener('click', refreshIntelligence);

  Object.assign(D, { refreshIntelligence, renderIntelligence });
})();
