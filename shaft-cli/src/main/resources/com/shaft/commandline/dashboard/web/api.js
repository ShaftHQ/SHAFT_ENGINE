(() => {
  const token = document.querySelector('meta[name="shaft-token"]')?.getAttribute('content') || '';

  const state = {
    catalog: null,
    catalogFetchedAt: 0,
    system: null,
    results: null,
    archives: [],
    archiveTrend: null,
    selectedArchive: '',
    resultsPage: 1,
    resultsPageSize: 50,
    batchMode: false,
    selectedBatchItems: [],
    liveProgress: null,
    schedules: null,
    lastLogSeq: 0,
    logLines: [],
    eventSource: null,
    sseBackoffMs: 1000,
    lastPreview: null
  };

  async function apiGet(path) {
    const res = await fetch(path);
    if (!res.ok) {
      throw new Error(`${path}: HTTP ${res.status}`);
    }
    return res.json();
  }

  async function apiPost(path, body) {
    const res = await fetch(path, {
      method: 'POST',
      headers: {
        'Content-Type': 'application/json',
        'X-SHAFT-Token': token
      },
      body: JSON.stringify(body || {})
    });
    const data = await res.json();
    if (!res.ok) {
      throw new Error(data.error || `HTTP ${res.status}`);
    }
    return data;
  }

  function esc(v) {
    return String(v ?? '').replace(/[&<>"']/g, c => ({
      '&': '&amp;',
      '<': '&lt;',
      '>': '&gt;',
      '"': '&quot;',
      "'": '&#39;'
    }[c]));
  }

  function showToast(msg) {
    const el = document.getElementById('toast-banner');
    if (!el) return;
    el.textContent = msg;
    el.classList.remove('hidden');
    clearTimeout(showToast._timer);
    showToast._timer = setTimeout(() => el.classList.add('hidden'), 4200);
  }

  function formatElapsed(sec) {
    const s = Math.max(0, Math.floor(sec || 0));
    const m = Math.floor(s / 60);
    const rem = s % 60;
    const h = Math.floor(m / 60);
    if (h > 0) return `${h}h ${String(m % 60).padStart(2, '0')}m ${String(rem).padStart(2, '0')}s`;
    return `${String(m).padStart(2, '0')}:${String(rem).padStart(2, '0')}`;
  }

  function switchTab(tabKey) {
    document.querySelectorAll('.nav-tab').forEach(b => {
      const active = b.dataset.tab === tabKey;
      b.classList.toggle('active', active);
      b.setAttribute('aria-selected', String(active));
    });
    document.querySelectorAll('.tab-panel').forEach(p => {
      p.classList.toggle('active', p.id === `tab-${tabKey}`);
    });
    if ((tabKey === 'runner' || tabKey === 'overview') && Date.now() - state.catalogFetchedAt > 2500) {
      window.ShaftDash?.refreshCatalog?.({ silent: true }).catch(() => {});
    }
  }

  function openModal(title, html) {
    const backdrop = document.getElementById('modal-backdrop');
    document.getElementById('modal-title').textContent = title;
    document.getElementById('modal-body').innerHTML = html;
    backdrop.classList.remove('hidden');
  }

  function closeModal() {
    document.getElementById('modal-backdrop')?.classList.add('hidden');
  }

  document.getElementById('modal-close')?.addEventListener('click', closeModal);
  document.getElementById('modal-backdrop')?.addEventListener('click', e => {
    if (e.target.id === 'modal-backdrop') closeModal();
  });

  window.ShaftDash = {
    token,
    state,
    apiGet,
    apiPost,
    esc,
    showToast,
    formatElapsed,
    switchTab,
    openModal,
    closeModal
  };
})();
