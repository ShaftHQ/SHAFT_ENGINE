(() => {
  const D = window.ShaftDash;
  const { state, apiGet, apiPost, esc, showToast, openModal } = D;

  let selectedPropFile = '';

  async function refreshPropertiesStudio() {
    try {
      const data = await apiGet('/api/properties');
      state.propertiesStudio = data;
      const files = data.files || [];
      if (!selectedPropFile && files.length > 0) {
        selectedPropFile = files[0].file;
      }
      renderPropertiesStudio();
    } catch (e) {
      const list = document.getElementById('prop-studio-rows');
      if (list) list.innerHTML = `<div class="warn-box">${esc(e.message)}</div>`;
    }
  }

  function renderPropertiesStudio() {
    const data = state.propertiesStudio;
    const sel = document.getElementById('prop-studio-file');
    const rowsEl = document.getElementById('prop-studio-rows');
    if (!data || !sel || !rowsEl) return;

    const files = data.files || [];
    sel.innerHTML = files.map(f =>
      `<option value="${esc(f.file)}" ${f.file === selectedPropFile ? 'selected' : ''}>${esc(f.file)}${f.profile ? ` (${esc(f.profile)})` : ''}</option>`
    ).join('') || '<option value="">No tracked property files found</option>';

    const current = files.find(f => f.file === selectedPropFile) || files[0];
    if (!current) {
      rowsEl.innerHTML = '<div class="muted">No tracked SHAFT property files found under src/main/resources/properties/ or src/test/resources/properties/.</div>';
      return;
    }
    selectedPropFile = current.file;
    const filter = (document.getElementById('prop-studio-search')?.value || '').trim().toLowerCase();
    const entries = (current.entries || []).filter(e =>
      !filter || e.key.toLowerCase().includes(filter) || (e.value || '').toLowerCase().includes(filter) || (e.comment || '').toLowerCase().includes(filter)
    );

    rowsEl.innerHTML = `
      <div class="table-wrap"><table class="data-table">
        <thead><tr><th>Key</th><th>Value</th><th>Action</th></tr></thead>
        <tbody>${entries.map((e, idx) => `<tr>
          <td><code>${esc(e.key)}</code>${e.comment ? `<div class="muted">${esc(e.comment)}</div>` : ''}</td>
          <td><input type="text" class="input-sm" id="prop-val-${idx}" value="${esc(e.value)}" style="width:100%;"></td>
          <td><button type="button" class="btn btn-secondary btn-xs" data-save-prop="${idx}" data-prop-key="${esc(e.key)}">Save</button></td>
        </tr>`).join('') || '<tr><td colspan="3" class="muted">No matching property entries.</td></tr>'}</tbody>
      </table></div>
    `;

    rowsEl.querySelectorAll('[data-save-prop]').forEach(btn => {
      btn.addEventListener('click', async () => {
        const key = btn.dataset.propKey;
        const val = document.getElementById(`prop-val-${btn.dataset.saveProp}`)?.value ?? '';
        await savePropertyUpdate(current.file, { [key]: val });
      });
    });
  }

  async function savePropertyUpdate(file, updates) {
    try {
      await apiPost('/api/properties', { file, updates });
      showToast(`Saved ${Object.keys(updates).join(', ')} to ${file}`);
      await refreshPropertiesStudio();
    } catch (e) {
      showToast(`Properties Studio: ${e.message}`);
    }
  }

  async function openEmailReportModal() {
    let status = { configured: false, host: '', port: 587, tlsMode: 'starttls', from: '' };
    try {
      status = await apiGet('/api/results/email/status');
    } catch (_) { /* ignore */ }

    const pillClass = status.configured ? 'badge-ok' : 'badge-warn';
    const pillText = status.configured
      ? `SMTP Ready (${status.tlsMode.toUpperCase()} · ${status.host}:${status.port})`
      : 'SMTP Unconfigured (mailto: fallback active)';

    openModal('Email Branded Allure Report', `
      <div style="margin-bottom:10px;"><span class="badge ${pillClass}">${esc(pillText)}</span></div>
      <div class="form-row-2">
        <label class="field"><span>Recipient Email (To)</span><input id="email-to" type="text" placeholder="qa-team@example.com"></label>
        <label class="field"><span>Subject</span><input id="email-subject" type="text" value="SHAFT Test Execution Report"></label>
      </div>
      <label class="field"><span>Note (Optional)</span><input id="email-note" type="text" placeholder="Nightly regression summary attached."></label>
      <label class="checkbox-inline" style="margin-bottom:12px;">
        <input id="email-attach-zip" type="checkbox" checked> Attach branded single-file Allure HTML zip (&le; 15 MB)
      </label>
      <div class="btn-group">
        <button type="button" id="btn-email-preview" class="btn btn-secondary btn-sm">Preview (Dry Run)</button>
        <button type="button" id="btn-email-send" class="btn btn-primary btn-sm">Send Email</button>
        <a id="email-mailto-link" class="btn btn-secondary btn-sm hidden" href="#">Open in Mail Client (mailto:)</a>
      </div>
      <div id="email-result-box" style="margin-top:12px;"></div>
    `);

    const runEmail = async dryRun => {
      const payload = {
        to: document.getElementById('email-to')?.value || '',
        subject: document.getElementById('email-subject')?.value || '',
        note: document.getElementById('email-note')?.value || '',
        archive: state.selectedArchive || '',
        attachAllureZip: Boolean(document.getElementById('email-attach-zip')?.checked),
        dryRun
      };
      const out = document.getElementById('email-result-box');
      try {
        const res = await apiPost('/api/results/email', payload);
        const mailto = document.getElementById('email-mailto-link');
        if (mailto && res.mailtoUrl) {
          mailto.href = res.mailtoUrl;
          mailto.classList.remove('hidden');
        }
        if (res.sent) {
          out.innerHTML = `<div class="info-banner">Email delivered via ${esc(res.tlsMode)} to ${esc((res.to || []).join(', '))}.</div>`;
        } else {
          out.innerHTML = `<div class="info-banner">${esc(res.message || 'Dry-run preview generated.')}</div><pre class="code-box">${esc(res.previewBody || '')}</pre>`;
        }
      } catch (e) {
        out.innerHTML = `<div class="warn-box">${esc(e.message)}</div>`;
      }
    };

    document.getElementById('btn-email-preview')?.addEventListener('click', () => runEmail(true));
    document.getElementById('btn-email-send')?.addEventListener('click', () => runEmail(false));
  }

  function openWebhookModal() {
    openModal('Webhook Notification Test', `
      <div class="form-row-2">
        <label class="field"><span>Provider</span>
          <select id="wh-provider">
            <option value="auto">Auto-Detect</option>
            <option value="slack">Slack</option>
            <option value="teams">Microsoft Teams</option>
            <option value="discord">Discord</option>
            <option value="json">Generic JSON</option>
          </select>
        </label>
        <label class="field"><span>Webhook URL (optional if in SecretsStore)</span><input id="wh-url" type="text" placeholder="https://hooks.slack.com/services/..."></label>
      </div>
      <label class="field"><span>Custom Message (Optional)</span><input id="wh-msg" type="text" placeholder="SHAFT execution update"></label>
      <label class="checkbox-inline" style="margin-bottom:12px;">
        <input id="wh-failure-only" type="checkbox"> Only trigger when run has failures
      </label>
      <div class="btn-group">
        <button type="button" id="btn-wh-dry" class="btn btn-secondary btn-sm">Preview Payload</button>
        <button type="button" id="btn-wh-send" class="btn btn-primary btn-sm">Send Test Notification</button>
      </div>
      <div id="wh-result-box" style="margin-top:12px;"></div>
    `);

    const runWh = async dryRun => {
      const out = document.getElementById('wh-result-box');
      try {
        const res = await apiPost('/api/notifications/webhook/test', {
          provider: document.getElementById('wh-provider')?.value || 'auto',
          url: document.getElementById('wh-url')?.value || '',
          message: document.getElementById('wh-msg')?.value || '',
          failureOnly: Boolean(document.getElementById('wh-failure-only')?.checked),
          dryRun
        });
        out.innerHTML = `<pre class="code-box">${esc(JSON.stringify(res, null, 2))}</pre>`;
      } catch (e) {
        out.innerHTML = `<div class="warn-box">${esc(e.message)}</div>`;
      }
    };
    document.getElementById('btn-wh-dry')?.addEventListener('click', () => runWh(true));
    document.getElementById('btn-wh-send')?.addEventListener('click', () => runWh(false));
  }

  document.getElementById('prop-studio-file')?.addEventListener('change', e => {
    selectedPropFile = e.target.value;
    renderPropertiesStudio();
  });
  document.getElementById('prop-studio-search')?.addEventListener('input', renderPropertiesStudio);
  document.getElementById('btn-prop-add')?.addEventListener('click', async () => {
    const file = document.getElementById('prop-studio-file')?.value || selectedPropFile;
    const key = (document.getElementById('prop-new-key')?.value || '').trim();
    const val = document.getElementById('prop-new-val')?.value || '';
    if (!file || !key) {
      showToast('Select a property file and enter a key name');
      return;
    }
    await savePropertyUpdate(file, { [key]: val });
  });
  document.getElementById('btn-open-email-modal')?.addEventListener('click', openEmailReportModal);
  document.getElementById('btn-open-webhook-modal')?.addEventListener('click', openWebhookModal);

  Object.assign(D, { refreshPropertiesStudio, renderPropertiesStudio, openEmailReportModal, openWebhookModal });
})();
