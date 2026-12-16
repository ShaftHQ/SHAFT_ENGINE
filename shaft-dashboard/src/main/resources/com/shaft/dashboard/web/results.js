(() => {
  const D = window.ShaftDash;
  const { state, apiGet, apiPost, esc, showToast, formatElapsed, openModal } = D;

  let progressTimer = null;

  function setSsePill(label, cls) {
    const pill = document.getElementById('sse-status-pill');
    if (!pill) return;
    pill.textContent = label;
    pill.className = `badge ${cls}`;
  }

  async function refreshTaskPills() {
    const wrap = document.getElementById('task-pills');
    if (!wrap) return;
    try {
      const data = await apiGet('/api/tasks');
      const tasks = (data.tasks || []).slice(0, 6);
      wrap.innerHTML = tasks.length === 0 ? '' : tasks.map(t => {
        const st = String(t.status || 'unknown').toLowerCase();
        const cls = st === 'running' ? 'badge-info' : (st === 'succeeded' ? 'badge-ok' : 'badge-warn');
        return `<span class="preset-chip"><span class="badge ${cls}">${esc(st)}</span> ${esc(t.name || t.id)}</span>`;
      }).join('');
    } catch (_) { /* ignore */ }
  }

  function startLogStream() {
    if (state.eventSource) state.eventSource.close();
    setSsePill('Connecting...', 'badge-info');
    const es = new EventSource(`/api/logs/stream?after=${state.lastLogSeq}`);
    state.eventSource = es;

    es.onopen = () => {
      state.sseBackoffMs = 1000;
      setSsePill('Live', 'badge-ok');
    };

    es.onmessage = ev => {
      state.sseBackoffMs = 1000;
      setSsePill('Live', 'badge-ok');
      try {
        const entry = JSON.parse(ev.data);
        if (entry.seq) state.lastLogSeq = Math.max(state.lastLogSeq, entry.seq);
        if (entry.line) {
          state.logLines.push(entry.line);
          if (state.logLines.length > 1200) state.logLines.shift();
          const box = document.getElementById('console-output');
          if (box) {
            const nearBottom = (box.scrollHeight - box.scrollTop - box.clientHeight) < 40;
            box.textContent = state.logLines.join('\n');
            if (nearBottom) box.scrollTop = box.scrollHeight;
          }
          D.updateFloatingHud?.(state.liveProgress, state.logLines);
        }
        if (entry.eventType === 'start') {
          state.hudDismissed = false;
          pollLiveProgress();
          refreshTaskPills();
        } else if (entry.eventType === 'end') {
          pollLiveProgress();
          refreshTaskPills();
          refreshResults().catch(() => {});
          D.refreshSchedules?.().catch(() => {});
          D.refreshOverview?.();
        }
      } catch (_) { /* ignore malformed SSE line */ }
    };

    es.onerror = () => {
      setSsePill('Reconnecting...', 'badge-warn');
      es.close();
      setTimeout(startLogStream, state.sseBackoffMs);
      state.sseBackoffMs = Math.min(10000, state.sseBackoffMs * 2);
    };
  }

  async function pollLiveProgress() {
    try {
      const lp = await apiGet('/api/runner/progress');
      renderLiveProgress(lp);
      if (lp.active && !progressTimer) {
        progressTimer = setInterval(pollLiveProgress, 1500);
      } else if (!lp.active && progressTimer) {
        clearInterval(progressTimer);
        progressTimer = null;
      }
    } catch (_) { /* ignore */ }
  }

  function renderLiveProgress(lp) {
    state.liveProgress = lp;
    D.updateFloatingHud?.(lp, state.logLines);
    const banner = document.getElementById('live-progress-banner');
    const stopBtn = document.getElementById('btn-stop-run');
    if (stopBtn) stopBtn.classList.toggle('hidden', !lp?.active);
    if (!banner || !lp || !lp.hasRun) {
      banner?.classList.add('hidden');
      return;
    }
    banner.classList.remove('hidden');
    const batchText = lp.batchMode ? ` · Batch ${lp.batchIndex}/${lp.batchTotal}` : '';
    banner.innerHTML = `
      <div><strong>${esc(lp.taskName)}</strong> · <span class="badge ${lp.active ? 'badge-info' : (lp.status === 'succeeded' ? 'badge-ok' : 'badge-err')}">${esc(lp.status)}</span>${batchText}</div>
      <div>Elapsed: <strong>${formatElapsed(lp.elapsedSeconds)}</strong> · Seen: ${lp.testsSeen || 0} · Passed: ${lp.passed || 0} · Failed: ${lp.failed || 0} · Skipped: ${lp.skipped || 0}</div>
    `;
  }

  function renderArchiveOptions() {
    const sel = document.getElementById('results-archive-select');
    const baseSel = document.getElementById('diff-base-select');
    const headSel = document.getElementById('diff-head-select');
    const archives = state.archives || [];
    const opts = ['<option value="">Current Workspace</option>',
      ...archives.map(a => `<option value="${esc(a.folder)}">${esc(a.folder)} (${a.passed}/${a.total} · ${a.passRatePct}%)</option>`)];
    sel.innerHTML = opts.join('');
    sel.value = state.selectedArchive || '';

    const diffOpts = ['<option value="current">Current Workspace</option>',
      ...archives.map(a => `<option value="${esc(a.folder)}">${esc(a.folder)}</option>`)];
    baseSel.innerHTML = diffOpts.join('');
    headSel.innerHTML = diffOpts.join('');
    if (archives.length > 0 && baseSel.value === headSel.value) {
      baseSel.value = archives[0].folder;
      headSel.value = 'current';
    }
  }

  async function refreshResults() {
    const pageSize = state.resultsShowAll ? 5000 : state.resultsPageSize;
    const params = new URLSearchParams({
      archive: state.selectedArchive || '',
      status: document.getElementById('results-status-filter').value || 'all',
      q: document.getElementById('results-search').value || '',
      page: String(state.resultsShowAll ? 1 : state.resultsPage),
      pageSize: String(pageSize)
    });
    const [res, arch] = await Promise.all([
      apiGet(`/api/results?${params}`),
      apiGet('/api/results/archives').catch(() => ({ archives: [] }))
    ]);
    state.results = res;
    state.archives = arch.archives || [];
    state.archiveTrend = arch.trendSummary || null;
    renderArchiveOptions();
    renderArchiveComparison();
    renderResults();
    refreshTaskPills();
    D.refreshIntelligence?.();
  }

  function renderArchiveComparison() {
    const sumEl = document.getElementById('archive-trend-summary');
    const bodyEl = document.getElementById('archive-comparison-body');
    const archives = state.archives || [];
    const trend = state.archiveTrend;
    if (sumEl) {
      if (trend && trend.totalArchives > 0) {
        const delta = trend.passRateDeltaPct !== undefined
          ? ` (${trend.passRateDeltaPct >= 0 ? '+' : ''}${trend.passRateDeltaPct}% vs previous)`
          : '';
        sumEl.textContent = `${trend.totalArchives} archived run(s) · Latest pass rate: ${trend.latestPassRatePct ?? 0}%${delta}`;
      } else {
        sumEl.textContent = 'No archived runs yet — completed runs will appear here automatically.';
      }
    }
    if (!bodyEl) return;
    if (archives.length === 0) {
      bodyEl.innerHTML = '<div class="muted" style="padding:8px 0;">No archived runs recorded yet.</div>';
      return;
    }
    const rows = archives.slice(0, 10).map(a => {
      const rate = a.passRatePct ?? 0;
      const active = state.selectedArchive === a.folder ? ' class="clickable active-row"' : ' class="clickable"';
      return `<tr${active} tabindex="0" data-arch-pick="${esc(a.folder)}">
        <td><code>${esc(a.folder)}</code></td>
        <td>${esc(a.modifiedAt || '—')}</td>
        <td>${esc(a.sourceType || 'auto')}</td>
        <td><div class="pass-bar"><span style="width:${Math.max(0, Math.min(100, rate))}%"></span></div> <strong>${rate}%</strong></td>
        <td>${esc(a.passed ?? 0)} / ${esc(a.total ?? 0)} (${esc(a.failedTotal ?? 0)} fail)</td>
      </tr>`;
    }).join('');
    bodyEl.innerHTML = `<table class="data-table"><thead><tr><th>Archive</th><th>Modified</th><th>Source</th><th>Pass Rate</th><th>Counts</th></tr></thead><tbody>${rows}</tbody></table>`;
    bodyEl.querySelectorAll('tr[data-arch-pick]').forEach(tr => {
      const open = () => selectArchiveAndOpen(tr.dataset.archPick);
      tr.addEventListener('click', open);
      tr.addEventListener('keydown', ev => {
        if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); open(); }
      });
    });
  }

  function renderResults() {
    const res = state.results;
    if (!res) return;
    const al = res.allure || {};
    const sf = res.surefire || {};
    const useAllure = al.hasResults || !sf.hasResults;
    const rows = useAllure ? (al.items || []) : (sf.cases || []);
    const total = useAllure ? (al.total || 0) : (sf.total || 0);
    const passed = useAllure ? (al.passed || 0) : (sf.passed || 0);
    const failed = useAllure ? ((al.failed || 0) + (al.broken || 0)) : ((sf.failures || 0) + (sf.errors || 0));
    const skipped = useAllure ? (al.skipped || 0) : (sf.skipped || 0);

    document.getElementById('results-summary-bar').innerHTML = `
      <div class="kpi-card"><div class="kpi-label">Total</div><div class="kpi-value">${total}</div><div class="kpi-sub">Source: ${esc(res.source || 'current')}</div></div>
      <div class="kpi-card"><div class="kpi-label">Passed</div><div class="kpi-value">${passed}</div></div>
      <div class="kpi-card"><div class="kpi-label">Failed / Broken</div><div class="kpi-value">${failed}</div></div>
      <div class="kpi-card"><div class="kpi-label">Skipped</div><div class="kpi-value">${skipped}</div></div>
    `;

    document.getElementById('results-table-body').innerHTML = rows.map((r, idx) => {
      const cls = r.status === 'passed' ? 'badge-ok' : (r.status === 'skipped' ? 'badge-warn' : 'badge-err');
      const tags = (r.classificationTags || []).map(t => `<span class="badge badge-info">${esc(t)}</span>`).join(' ');
      const dur = r.durationMs ? `${r.durationMs}ms` : (r.time ? `${r.time}s` : '-');
      return `<tr class="clickable" tabindex="0" data-row-idx="${idx}">
        <td><span class="badge ${cls}">${esc(r.status)}</span></td>
        <td><strong>${esc(r.name)}</strong></td>
        <td><code>${esc(r.className || '')}</code></td>
        <td>${tags}</td>
        <td>${esc(dur)}</td>
        <td>${esc((r.message || '').slice(0, 120))}</td>
      </tr>`;
    }).join('') || '<tr><td colspan="6" class="muted">No test results found for the selected source and filter.</td></tr>';

    document.querySelectorAll('#results-table-body tr[data-row-idx]').forEach(tr => {
      const open = () => showRowDetail(rows[Number(tr.dataset.rowIdx)]);
      tr.addEventListener('click', open);
      tr.addEventListener('keydown', ev => {
        if (ev.key === 'Enter' || ev.key === ' ') { ev.preventDefault(); open(); }
      });
    });

    const pageInfo = useAllure ? al : sf;
    const showAllLabel = state.resultsShowAll ? 'Paginate' : 'Show All';
    document.getElementById('results-pagination').innerHTML =
      `<button class="btn btn-secondary btn-xs" id="btn-prev-page" ${state.resultsShowAll || pageInfo.page <= 1 ? 'disabled' : ''}>Prev</button>`
      + `<span>Page ${pageInfo.page || 1} of ${pageInfo.totalPages || 1} (${pageInfo.filteredTotal || 0} matching)</span>`
      + `<button class="btn btn-secondary btn-xs" id="btn-next-page" ${state.resultsShowAll || pageInfo.page >= pageInfo.totalPages ? 'disabled' : ''}>Next</button>`
      + `<button class="btn btn-secondary btn-xs" id="btn-toggle-show-all">${showAllLabel}</button>`;
    document.getElementById('btn-prev-page')?.addEventListener('click', () => { state.resultsPage--; refreshResults(); });
    document.getElementById('btn-next-page')?.addEventListener('click', () => { state.resultsPage++; refreshResults(); });
    document.getElementById('btn-toggle-show-all')?.addEventListener('click', () => {
      state.resultsShowAll = !state.resultsShowAll;
      state.resultsPage = 1;
      refreshResults();
    });
  }

  async function showRowDetail(row) {
    if (!row) return;
    const archParam = state.selectedArchive ? `&archive=${encodeURIComponent(state.selectedArchive)}` : '';
    const atts = row.attachments || [];
      const images = atts.filter(a => /\.(png|jpe?g|webp)$/i.test(a.source));
      const videos = atts.filter(a => /\.(mp4|webm)$/i.test(a.source));
      const hars = atts.filter(a => /\.(har|json)$/i.test(a.source));
      const others = atts.filter(a => !/\.(png|jpe?g|webp|mp4|webm)$/i.test(a.source));

      const stepsHtml = renderStepTree(row.steps || [], archParam);
      const mediaHtml = [
        ...videos.map(v => {
          const mediaUrl = `/api/results/media?file=${encodeURIComponent(v.source)}${archParam}`;
          return `<div class="media-card"><strong>${esc(v.name)} (${esc(v.source)})</strong><video class="att-video" controls preload="metadata" src="${mediaUrl}"></video></div>`;
        }),
        ...images.map((img, i) => {
          const imgUrl = `/api/results/attachment?file=${encodeURIComponent(img.source)}${archParam}`;
          return `<div class="media-card"><strong>${esc(img.name)}</strong><img class="att-img clickable-thumb" data-lb-idx="${i}" src="${imgUrl}" alt="${esc(img.name)}"></div>`;
        })
      ].join('') || '<div class="muted">No screenshots or video recordings attached to this test.</div>';

      const otherAttHtml = others.map((att, idx) => {
        const url = `/api/results/attachment?file=${encodeURIComponent(att.source)}${archParam}`;
        return `<div style="margin-top:6px;display:flex;gap:8px;align-items:center;">
          <button type="button" class="btn btn-secondary btn-xs" data-att-preview="${esc(url)}" data-att-name="${esc(att.name || att.source)}">Preview</button>
          <a href="${url}" target="_blank" rel="noopener">${esc(att.name || att.source)} (${esc(att.source)})</a>
        </div>`;
      }).join('') + (others.length ? '<pre id="att-inline-preview" class="code-box hidden" style="margin-top:8px;"></pre>' : '');

      openModal(row.name || 'Test Details', `
        <div class="btn-group modal-tabs" style="margin-bottom:12px;">
          <button type="button" class="btn btn-secondary btn-xs active" data-detail-tab="overview">Overview &amp; Steps (${(row.steps || []).length})</button>
          <button type="button" class="btn btn-secondary btn-xs" data-detail-tab="media">Media &amp; Lightbox (${images.length + videos.length})</button>
          <button type="button" class="btn btn-secondary btn-xs" data-detail-tab="har">HAR Waterfall (${hars.length})</button>
        </div>
        <div id="detail-pane-overview" class="detail-pane">
          <p><strong>Class:</strong> <code>${esc(row.className || '')}</code> · <strong>Status:</strong> ${esc(row.status)} · <strong>Duration:</strong> ${row.durationMs || 0}ms</p>
          ${row.message ? `<pre class="code-box">${esc(row.message)}</pre>` : ''}
          ${row.trace ? `<h4 style="margin-top:12px;">Stacktrace</h4><pre class="code-box">${esc(row.trace)}</pre>` : ''}
          ${stepsHtml ? `<h4 style="margin-top:12px;">Step Timeline</h4>${stepsHtml}` : ''}
          ${otherAttHtml ? `<h4 style="margin-top:12px;">Text &amp; Log Attachments</h4>${otherAttHtml}` : ''}
        </div>
        <div id="detail-pane-media" class="detail-pane hidden">${mediaHtml}</div>
        <div id="detail-pane-har" class="detail-pane hidden">
          ${hars.length ? `
            <div class="filter-bar"><select id="har-file-select" class="input-sm">${hars.map(h => `<option value="${esc(h.source)}">${esc(h.name)} (${esc(h.source)})</option>`).join('')}</select></div>
            <div id="har-waterfall-container" class="muted">Select a HAR/API attachment to inspect the redacted waterfall.</div>
          ` : '<div class="muted">No .har or API .json capture attached to this test.</div>'}
        </div>
      `);

      const bodyEl = document.getElementById('modal-body');
      bodyEl.querySelectorAll('[data-detail-tab]').forEach(btn => {
        btn.addEventListener('click', () => {
          const target = btn.dataset.detailTab;
          bodyEl.querySelectorAll('[data-detail-tab]').forEach(b => b.classList.toggle('active', b === btn));
          bodyEl.querySelectorAll('.detail-pane').forEach(p => p.classList.toggle('hidden', p.id !== `detail-pane-${target}`));
          if (target === 'har' && hars.length) {
            loadHarWaterfall(document.getElementById('har-file-select')?.value || hars[0].source, archParam);
          }
        });
      });

      bodyEl.querySelectorAll('[data-lb-idx]').forEach(img => {
        img.addEventListener('click', () => openLightbox(images, Number(img.dataset.lbIdx), archParam));
      });
      bodyEl.querySelectorAll('[data-att-preview]').forEach(btn => {
        btn.addEventListener('click', async () => {
          const pre = document.getElementById('att-inline-preview');
          if (!pre) return;
          pre.classList.remove('hidden');
          pre.textContent = `Loading ${btn.dataset.attName}...`;
          try {
            const headers = D.token ? { Authorization: `Bearer ${D.token}` } : {};
            const r = await fetch(btn.dataset.attPreview, { headers });
            if (!r.ok) throw new Error(`HTTP ${r.status}`);
            const text = await r.text();
            pre.textContent = text.slice(0, 12000);
          } catch (e) {
            pre.textContent = 'Preview failed: ' + e.message;
          }
        });
      });

      document.getElementById('har-file-select')?.addEventListener('change', e => loadHarWaterfall(e.target.value, archParam));
  }

  function renderStepTree(steps, archParam) {
    if (!steps || !steps.length) return '';
    return `<div class="step-timeline">${steps.map(s => {
      const cls = s.status === 'passed' ? 'badge-ok' : (s.status === 'skipped' ? 'badge-warn' : 'badge-err');
      const nested = renderStepTree(s.steps || [], archParam);
      const stepAtts = (s.attachments || []).map(a =>
        `<span class="badge badge-info">${esc(a.name || a.source)}</span>`
      ).join(' ');
      return `<div class="timeline-step">
        <div class="timeline-step-head">
          <span><span class="badge ${cls}">${esc(s.status)}</span> <strong>${esc(s.name)}</strong> ${stepAtts}</span>
          <span class="muted">${s.durationMs || 0}ms</span>
        </div>
        ${nested}
      </div>`;
    }).join('')}</div>`;
  }

  async function loadHarWaterfall(file, archParam) {
    const out = document.getElementById('har-waterfall-container');
    if (!out || !file) return;
    out.textContent = 'Loading HAR waterfall...';
    try {
      const data = await apiGet(`/api/results/har?file=${encodeURIComponent(file)}${archParam}`);
      const entries = data.entries || [];
      const totalMs = Math.max(1, data.totalDurationMs || 1);
      if (!entries.length) {
        out.innerHTML = '<div class="muted">No HTTP transactions found in capture.</div>';
        return;
      }
      out.innerHTML = `
        <div class="info-banner">Format: <code>${esc(data.format)}</code> · Requests: <strong>${data.entryCount}</strong> · Span: <strong>${Math.round(totalMs)}ms</strong> · Auth Redactions: <strong>${data.redactedCount || 0}</strong></div>
        <div class="table-wrap"><table class="data-table">
          <thead><tr><th>Method</th><th>Status</th><th>URL</th><th>Duration</th><th>Timeline</th></tr></thead>
          <tbody>${entries.map((e, idx) => {
            const leftPct = Math.min(95, Math.max(0, ((e.startOffsetMs || 0) / totalMs) * 100));
            const widthPct = Math.max(3, Math.min(100 - leftPct, ((e.durationMs || 1) / totalMs) * 100));
            const stCls = e.status >= 400 ? 'badge-err' : (e.status >= 300 ? 'badge-warn' : 'badge-ok');
            return `<tr class="clickable" data-har-row="${idx}">
              <td><span class="badge badge-info">${esc(e.method)}</span></td>
              <td><span class="badge ${stCls}">${e.status || '-'}</span></td>
              <td style="word-break:break-all;"><code>${esc(e.url)}</code></td>
              <td>${Math.round(e.durationMs || 0)}ms</td>
              <td style="min-width:140px;"><div class="waterfall-track"><div class="waterfall-bar" style="margin-left:${leftPct.toFixed(1)}%;width:${widthPct.toFixed(1)}%;"></div></div></td>
            </tr>`;
          }).join('')}</tbody>
        </table></div>
        <div id="har-entry-detail" style="margin-top:10px;"></div>
      `;
      out.querySelectorAll('[data-har-row]').forEach(tr => {
        tr.addEventListener('click', () => {
          const item = entries[Number(tr.dataset.harRow)];
          const det = document.getElementById('har-entry-detail');
          if (!det || !item) return;
          det.innerHTML = `
            <div class="check-item" style="flex-direction:column;align-items:stretch;">
              <div><strong>${esc(item.method)} ${esc(item.url)}</strong> (${item.status})</div>
              <pre class="code-box">${esc(JSON.stringify({ requestHeaders: item.requestHeaders, responseHeaders: item.responseHeaders, requestBodyPreview: item.requestBodyPreview, responseBodyPreview: item.responseBodyPreview }, null, 2))}</pre>
            </div>`;
        });
      });
    } catch (e) {
      out.innerHTML = `<div class="warn-box">${esc(e.message)}</div>`;
    }
  }

  function openLightbox(images, startIdx, archParam) {
    let idx = Math.max(0, Math.min(startIdx, images.length - 1));
    const overlay = document.createElement('div');
    overlay.className = 'lightbox-overlay';
    const render = () => {
      const img = images[idx];
      const url = `/api/results/attachment?file=${encodeURIComponent(img.source)}${archParam}`;
      overlay.innerHTML = `
        <div class="lightbox-card">
          <div class="lightbox-head">
            <strong>${esc(img.name)} (${idx + 1}/${images.length})</strong>
            <div class="btn-group">
              <button type="button" class="btn btn-secondary btn-xs" id="lb-prev" ${idx <= 0 ? 'disabled' : ''}>Prev</button>
              <button type="button" class="btn btn-secondary btn-xs" id="lb-next" ${idx >= images.length - 1 ? 'disabled' : ''}>Next</button>
              <button type="button" class="btn btn-secondary btn-xs" id="lb-close">Close</button>
            </div>
          </div>
          <img src="${url}" alt="${esc(img.name)}" class="lightbox-img">
        </div>`;
      overlay.querySelector('#lb-prev')?.addEventListener('click', () => { idx--; render(); });
      overlay.querySelector('#lb-next')?.addEventListener('click', () => { idx++; render(); });
      overlay.querySelector('#lb-close')?.addEventListener('click', () => overlay.remove());
    };
    overlay.addEventListener('click', e => { if (e.target === overlay) overlay.remove(); });
    render();
    document.body.appendChild(overlay);
  }

  function selectArchiveAndOpen(folder) {
    state.selectedArchive = folder || '';
    state.resultsPage = 1;
    refreshResults().catch(() => {});
  }

  document.getElementById('btn-stop-run')?.addEventListener('click', async () => {
    const tid = state.liveProgress?.taskId;
    if (!tid) return;
    try {
      await apiPost('/api/runner/stop', { taskId: tid });
      showToast('Stop signal sent');
      pollLiveProgress();
    } catch (e) { showToast(e.message); }
  });

  document.getElementById('btn-rerun-failed')?.addEventListener('click', async () => {
    try {
      const res = await apiPost('/api/runner/rerun-failed', {});
      state.hudDismissed = false;
      showToast(res.message || 'Re-running failed tests');
      pollLiveProgress();
    } catch (e) { showToast(e.message); }
  });

  document.getElementById('btn-build-allure')?.addEventListener('click', async () => {
    try {
      const res = await apiPost('/api/results/allure-build', {});
      showToast(res.message || 'Building Allure report');
    } catch (e) { showToast(e.message); }
  });

  document.getElementById('btn-open-allure')?.addEventListener('click', async () => {
    try {
      await apiPost('/api/results/open-allure', {});
      showToast('Opening Allure HTML report');
    } catch (e) { showToast(e.message); }
  });

  document.getElementById('btn-clear-console')?.addEventListener('click', () => {
    state.logLines = [];
    document.getElementById('console-output').textContent = '';
  });

  document.getElementById('btn-view-live-results')?.addEventListener('click', () => {
    selectArchiveAndOpen('');
  });

  document.getElementById('results-archive-select')?.addEventListener('change', e => {
    state.selectedArchive = e.target.value;
    state.resultsPage = 1;
    refreshResults();
  });
  document.getElementById('results-status-filter')?.addEventListener('change', () => { state.resultsPage = 1; refreshResults(); });
  document.getElementById('results-search')?.addEventListener('input', () => { state.resultsPage = 1; refreshResults(); });
  document.getElementById('btn-refresh-results')?.addEventListener('click', () => refreshResults());

  document.getElementById('btn-export-md')?.addEventListener('click', () => {
    window.location.href = `/api/results/export?format=md&archive=${encodeURIComponent(state.selectedArchive || '')}`;
  });
  document.getElementById('btn-export-csv')?.addEventListener('click', () => {
    window.location.href = `/api/results/export?format=csv&archive=${encodeURIComponent(state.selectedArchive || '')}`;
  });
  document.getElementById('btn-prune-archives')?.addEventListener('click', async () => {
    try {
      const res = await apiPost('/api/results/archives/prune', { keep: 10 });
      showToast(`Pruned ${res.deletedCount} archive(s); kept ${res.keptCount}`);
      await refreshResults();
    } catch (e) { showToast(e.message); }
  });

  function renderDiffSection(title, items, cls) {
    if (!items || items.length === 0) return '';
    return `<div style="margin-top:10px;"><strong>${esc(title)} (${items.length})</strong><ul style="margin:4px 0 0 18px;">` +
      items.slice(0, 40).map(item => {
        const tags = (item.classificationTags || []).map(t => `<span class="badge badge-info">${esc(t)}</span>`).join(' ');
        const msg = item.message ? `<div class="muted">${esc(item.message)}</div>` : '';
        return `<li><span class="badge ${cls}">${esc(item.baseStatus)} → ${esc(item.headStatus)}</span> <strong>${esc(item.name)}</strong> <code>${esc(item.className || '')}</code> ${tags}${msg}</li>`;
      }).join('') +
      '</ul></div>';
  }

  document.getElementById('btn-run-diff')?.addEventListener('click', async () => {
    const base = document.getElementById('diff-base-select').value;
    const head = document.getElementById('diff-head-select').value;
    try {
      const diff = await apiGet(`/api/results/diff?base=${encodeURIComponent(base)}&head=${encodeURIComponent(head)}`);
      const out = document.getElementById('diff-output');
      out.classList.remove('hidden');
      out.className = 'info-banner';
      out.innerHTML = `<div><strong>Diff (${esc(diff.base)} → ${esc(diff.head)}):</strong>
        Regressions: <strong>${(diff.regressions || []).length}</strong> ·
        Fixed: <strong>${(diff.fixed || []).length}</strong> ·
        Still Failing: <strong>${(diff.stillFailing || []).length}</strong> ·
        Added: <strong>${(diff.newlyAdded || []).length}</strong> ·
        Removed: <strong>${(diff.removed || []).length}</strong> ·
        Unchanged: ${diff.unchangedCount || 0}</div>` +
        renderDiffSection('Regressions', diff.regressions, 'badge-err') +
        renderDiffSection('Fixed', diff.fixed, 'badge-ok') +
        renderDiffSection('Still Failing', diff.stillFailing, 'badge-warn') +
        renderDiffSection('Newly Added', diff.newlyAdded, 'badge-info') +
        renderDiffSection('Removed', diff.removed, 'badge-muted');
    } catch (e) { showToast(e.message); }
  });

  Object.assign(D, { startLogStream, pollLiveProgress, renderLiveProgress, renderArchiveOptions, refreshResults, renderResults, selectArchiveAndOpen });
})();
