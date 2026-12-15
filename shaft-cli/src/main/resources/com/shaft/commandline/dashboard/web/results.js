(() => {
  const D = window.ShaftDash;
  const { state, apiGet, apiPost, esc, showToast, formatElapsed, openModal } = D;

  let progressTimer = null;

  function startLogStream() {
    if (state.eventSource) state.eventSource.close();
    const es = new EventSource(`/api/logs/stream?after=${state.lastLogSeq}`);
    state.eventSource = es;

    es.onmessage = ev => {
      state.sseBackoffMs = 1000;
      try {
        const entry = JSON.parse(ev.data);
        if (entry.seq) state.lastLogSeq = Math.max(state.lastLogSeq, entry.seq);
        if (entry.line) {
          state.logLines.push(entry.line);
          if (state.logLines.length > 1200) state.logLines.shift();
          const box = document.getElementById('console-output');
          if (box) {
            box.textContent = state.logLines.join('\n');
            box.scrollTop = box.scrollHeight;
          }
        }
        if (entry.eventType === 'start') {
          pollLiveProgress();
        } else if (entry.eventType === 'end') {
          pollLiveProgress();
          refreshResults().catch(() => {});
          D.refreshSchedules?.().catch(() => {});
        }
      } catch (_) { /* ignore malformed SSE line */ }
    };

    es.onerror = () => {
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
    const params = new URLSearchParams({
      archive: state.selectedArchive || '',
      status: document.getElementById('results-status-filter').value || 'all',
      q: document.getElementById('results-search').value || '',
      page: String(state.resultsPage),
      pageSize: String(state.resultsPageSize)
    });
    const [res, arch] = await Promise.all([
      apiGet(`/api/results?${params}`),
      apiGet('/api/results/archives').catch(() => ({ archives: [] }))
    ]);
    state.results = res;
    state.archives = arch.archives || [];
    state.archiveTrend = arch.trendSummary || null;
    renderArchiveOptions();
    renderResults();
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
      return `<tr class="clickable" data-row-idx="${idx}">
        <td><span class="badge ${cls}">${esc(r.status)}</span></td>
        <td><strong>${esc(r.name)}</strong></td>
        <td><code>${esc(r.className || '')}</code></td>
        <td>${tags}</td>
        <td>${esc(dur)}</td>
        <td>${esc((r.message || '').slice(0, 120))}</td>
      </tr>`;
    }).join('') || '<tr><td colspan="6" class="muted">No test results found for the selected source and filter.</td></tr>';

    document.querySelectorAll('#results-table-body tr[data-row-idx]').forEach(tr => {
      tr.addEventListener('click', () => showRowDetail(rows[Number(tr.dataset.rowIdx)]));
    });

    const pageInfo = useAllure ? al : sf;
    document.getElementById('results-pagination').innerHTML =
      `<button class="btn btn-secondary btn-xs" id="btn-prev-page" ${pageInfo.page <= 1 ? 'disabled' : ''}>Prev</button>`
      + `<span>Page ${pageInfo.page || 1} of ${pageInfo.totalPages || 1} (${pageInfo.filteredTotal || 0} matching)</span>`
      + `<button class="btn btn-secondary btn-xs" id="btn-next-page" ${pageInfo.page >= pageInfo.totalPages ? 'disabled' : ''}>Next</button>`;
    document.getElementById('btn-prev-page')?.addEventListener('click', () => { state.resultsPage--; refreshResults(); });
    document.getElementById('btn-next-page')?.addEventListener('click', () => { state.resultsPage++; refreshResults(); });
  }

  async function showRowDetail(row) {
    if (!row) return;
    const archParam = state.selectedArchive ? `&archive=${encodeURIComponent(state.selectedArchive)}` : '';
    const attHtml = (row.attachments || []).map(att => {
      const url = `/api/results/attachment?file=${encodeURIComponent(att.source)}${archParam}`;
      if (/\.(png|jpe?g|webp)$/i.test(att.source)) {
        return `<div style="margin-top:10px;"><strong>${esc(att.name)}</strong><br><img class="att-img" src="${url}" alt="${esc(att.name)}"></div>`;
      }
      return `<div style="margin-top:8px;"><a href="${url}" target="_blank" rel="noopener">${esc(att.name)} (${esc(att.source)})</a></div>`;
    }).join('');
    openModal(row.name || 'Test Details', `
      <p><strong>Class:</strong> <code>${esc(row.className || '')}</code> · <strong>Status:</strong> ${esc(row.status)}</p>
      ${row.message ? `<pre class="code-box">${esc(row.message)}</pre>` : ''}
      ${row.trace ? `<h4 style="margin-top:12px;">Stacktrace</h4><pre class="code-box">${esc(row.trace)}</pre>` : ''}
      ${attHtml ? `<h4 style="margin-top:12px;">Attachments</h4>${attHtml}` : ''}
    `);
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

  document.getElementById('btn-run-diff')?.addEventListener('click', async () => {
    const base = document.getElementById('diff-base-select').value;
    const head = document.getElementById('diff-head-select').value;
    try {
      const diff = await apiGet(`/api/results/diff?base=${encodeURIComponent(base)}&head=${encodeURIComponent(head)}`);
      const out = document.getElementById('diff-output');
      out.classList.remove('hidden');
      out.className = 'info-banner';
      out.innerHTML = `<strong>Diff (${esc(diff.base)} → ${esc(diff.head)}):</strong>
        Regressions: <strong>${(diff.regressions || []).length}</strong> ·
        Fixed: <strong>${(diff.fixed || []).length}</strong> ·
        Still Failing: <strong>${(diff.stillFailing || []).length}</strong> ·
        Added: <strong>${(diff.newlyAdded || []).length}</strong> ·
        Removed: <strong>${(diff.removed || []).length}</strong> ·
        Unchanged: ${diff.unchangedCount || 0}`;
    } catch (e) { showToast(e.message); }
  });

  Object.assign(D, { startLogStream, pollLiveProgress, renderLiveProgress, renderArchiveOptions, refreshResults, renderResults, selectArchiveAndOpen });
})();
