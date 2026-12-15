package com.shaft.tools.internal.support;

import lombok.Getter;

@Getter
@SuppressWarnings("SpellCheckingInspection")
public enum HTMLHelper {
    CHECKPOINT_COUNTER("""
            <!DOCTYPE html>
            <html lang="en">
            <head>
              <meta charset="UTF-8">
              <meta name="viewport" content="width=device-width, initial-scale=1.0">
              <title>SHAFT Overview</title>
              <style>
            """ + ReportHtmlTheme.style() + """
                .donut {
                  width: 180px;
                  height: 180px;
                  border-radius: 50%;
                  background: conic-gradient(var(--shaft-pass) ${CHECKPOINTS_PASSED_DEGREES}deg, var(--shaft-fail) 0);
                  box-shadow: inset 0 0 0 28px var(--shaft-surface);
                }
                .filter-bar { display: flex; align-items: center; gap: 8px; margin-bottom: 10px; font-size: 0.9em; flex-wrap: wrap; }
                .filter-bar input { accent-color: var(--shaft-fail); }
                .filter-bar select { font: inherit; padding: 2px 6px; border: 1px solid var(--shaft-border); border-radius: 4px; background: var(--shaft-surface); color: var(--shaft-text); max-width: 60ch; }
                .table-wrap.fail-only tr.checkpoint-row[data-status="PASS"] { display: none; }
                tr.checkpoint-row.test-hidden { display: none; }
                .checkpoint-test-link { font: inherit; color: var(--shaft-primary); background: none; border: none; padding: 0; cursor: pointer; text-decoration: underline; text-underline-offset: 2px; }
                .checkpoint-test-link:hover { text-decoration: none; }
              </style>
            </head>
            <body>
              <div class="report-shell">
                <header class="report-header">
                  <div class="report-header-inner">
                    <span class="brand-mark">S</span>
                    <div>
                      <h1>SHAFT Overview</h1>
                      <p class="subtitle">Suite checkpoints, validations, and captured traces</p>
                    </div>
                  </div>
                </header>
                <main class="report-main">
                  <section class="panel">
                    <h2>Summary</h2>
                    <div class="metric-grid">
                      <div class="metric-card"><div class="metric-label">Total</div><div class="metric-value">${CHECKPOINTS_TOTAL}</div></div>
                      <div class="metric-card"><div class="metric-label">Passed</div><div class="metric-value">${CHECKPOINTS_PASSED}</div></div>
                      <div class="metric-card"><div class="metric-label">Failed</div><div class="metric-value">${CHECKPOINTS_FAILED}</div></div>
                      <div class="metric-card"><div class="metric-label">Traces captured</div><div class="metric-value">${TRACES_CAPTURED}</div></div>
                      <div class="metric-card">
                        <div class="metric-label">Pass Ratio</div>
                        <div class="donut-wrap">
                          <div class="donut" role="img" aria-label="${CHECKPOINTS_PASSED} of ${CHECKPOINTS_TOTAL} checkpoints passed"></div>
                          <div class="donut-center">${CHECKPOINTS_PASSED_PERCENTAGE_LABEL}%</div>
                        </div>
                        <div class="chart-legend">
                          <span class="legend-item"><span class="legend-swatch pass"></span>Passed: ${CHECKPOINTS_PASSED}</span>
                          <span class="legend-item"><span class="legend-swatch fail"></span>Failed: ${CHECKPOINTS_FAILED}</span>
                        </div>
                      </div>
                    </div>
                  </section>
                  <section class="panel">
                    <h2>By type</h2>
                    <div class="table-wrap">
                      <table>
                        <thead>
                          <tr><th>Type</th><th>Passed</th><th>Failed</th><th>Total</th></tr>
                        </thead>
                        <tbody>
                          <tr><td>Assertion</td><td>${ASSERTIONS_PASSED}</td><td>${ASSERTIONS_FAILED}</td><td>${ASSERTIONS_TOTAL}</td></tr>
                          <tr><td>Verification</td><td>${VERIFICATIONS_PASSED}</td><td>${VERIFICATIONS_FAILED}</td><td>${VERIFICATIONS_TOTAL}</td></tr>
                        </tbody>
                      </table>
                    </div>
                  </section>
                  <section class="panel">
                    <h2>Details</h2>
                    <div class="filter-bar">
                      <label>
                        <input type="checkbox" id="shaft-fail-only" onchange="document.getElementById('shaft-checkpoints').classList.toggle('fail-only', this.checked)">
                        Show failures only
                      </label>
                      <label>
                        Filter by test:
                        <select id="shaft-test-filter" onchange="shaftFilterCheckpointsByTest(this.value)">
                          <option value="">All tests</option>${CHECKPOINTS_TEST_OPTIONS}
                        </select>
                      </label>
                    </div>
                    <div class="table-wrap" id="shaft-checkpoints">
                      <table>
                        <thead>
                          <tr><th>ID</th><th>Test</th><th>Type</th><th>Message</th><th>Status</th></tr>
                        </thead>
                        <tbody>${CHECKPOINTS_DETAILS}</tbody>
                      </table>
                    </div>
                    <script>
                      function shaftFilterCheckpointsByTest(selectedTest) {
                        document.querySelectorAll('#shaft-checkpoints tr.checkpoint-row').forEach(function (row) {
                          row.classList.toggle('test-hidden', selectedTest !== '' && row.getAttribute('data-test') !== selectedTest);
                        });
                      }
                      function shaftFocusTestFromCell(cell) {
                        var row = cell.closest('tr.checkpoint-row');
                        if (!row) { return; }
                        var testId = row.getAttribute('data-test');
                        var selector = document.getElementById('shaft-test-filter');
                        if (selector) { selector.value = testId; }
                        shaftFilterCheckpointsByTest(testId);
                      }
                    </script>
                  </section>
                </main>
              </div>
            </body>
            </html>"""),
    CHECKPOINT_DETAILS_FORMAT("<tr class=\"checkpoint-row\" data-status=\"%s\" data-test=\"%s\"><td>%d</td><td class=\"checkpoint-test\">%s</td><td>%s</td><td>%s</td><td><span class=\"status-chip %s\">%s</span></td></tr>"),

    EXECUTION_SUMMARY("""
            <!DOCTYPE html>
            <html lang="en">
            <head>
              <meta charset="UTF-8">
              <meta name="viewport" content="width=device-width, initial-scale=1.0">
              <title>Execution Summary Report</title>
              <style>
            """ + ReportHtmlTheme.style() + """
                .header-row { display: flex; align-items: center; justify-content: space-between; gap: 16px; width: 100%; max-width: 1180px; margin: 0 auto; flex-wrap: wrap; }
                .theme-toggle { background: rgba(255, 255, 255, .12); color: var(--shaft-on-dark); border: 1px solid rgba(255, 255, 255, .28); font-size: 12px; min-height: 34px; padding: 6px 12px; }
                .kpi-strip { display: grid; grid-template-columns: repeat(auto-fit, minmax(150px, 1fr)); gap: 10px; }
                .kpi-card { padding: 12px 14px; border: 1px solid var(--shaft-border); border-radius: 8px; background: rgba(var(--shaft-primary-rgb), .04); display: flex; flex-direction: column; justify-content: space-between; gap: 4px; }
                .kpi-card .metric-value { font-size: 22px; line-height: 1.15; }
                .kpi-sub { font-size: 12px; color: var(--shaft-text-muted); font-weight: 600; }
                .donut-row { display: flex; align-items: center; gap: 12px; }
                .donut-sm { width: 58px; height: 58px; border-radius: 50%; flex: 0 0 auto; background: conic-gradient(var(--shaft-pass) 0% ${CASES_PASSED_PERCENTAGE_PIE}%, var(--shaft-fail) ${CASES_PASSED_PERCENTAGE_PIE}% ${CASES_FAILED_PERCENTAGE_PIE}%, var(--shaft-warn) ${CASES_FAILED_PERCENTAGE_PIE}%); box-shadow: inset 0 0 0 11px var(--shaft-surface); }
                .validation-donut-sm { width: 52px; height: 52px; border-radius: 50%; flex: 0 0 auto; background: conic-gradient(var(--shaft-pass) ${VALIDATION_PASSED_PERCENTAGE_PIE}deg, var(--shaft-fail) 0); box-shadow: inset 0 0 0 10px var(--shaft-surface); }
                .pill-row { display: flex; flex-wrap: wrap; align-items: center; gap: 8px; margin-bottom: 10px; }
                .sortable-th { cursor: pointer; user-select: none; }
                .sortable-th:hover { background: rgba(var(--shaft-primary-rgb), .14); }
                .forensics-drawer { margin-top: 6px; border: 1px solid var(--shaft-border); border-radius: 6px; background: rgba(var(--shaft-primary-rgb), .03); }
                .forensics-drawer summary { padding: 6px 10px; font-size: 12px; color: var(--shaft-primary); }
                .forensics-body { padding: 8px 10px 10px; font-size: 12px; display: grid; gap: 8px; }
                .code-inline { display: flex; align-items: center; justify-content: space-between; gap: 8px; padding: 6px 10px; border-radius: 6px; background: var(--shaft-deep); color: var(--shaft-on-dark); font-family: ui-monospace, SFMono-Regular, Consolas, monospace; font-size: 12px; overflow-wrap: anywhere; }
                .step-list { margin: 0; padding-left: 18px; color: var(--shaft-text-muted); }
                .healed-grid { display: grid; gap: 10px; }
                .healed-card { padding: 12px; border: 1px solid rgba(183, 121, 31, .42); border-radius: 8px; background: rgba(183, 121, 31, .06); }
                .visually-hidden { position: absolute; width: 1px; height: 1px; overflow: hidden; clip: rect(0 0 0 0); white-space: nowrap; }
                tr.case-hidden { display: none; }
              </style>
            </head>
            <body>
              <div class="report-shell">
                <header class="report-header" role="banner">
                  <div class="header-row">
                    <div class="report-header-inner" style="width:auto;margin:0;">
                      <span class="brand-mark" aria-hidden="true">S</span>
                      <div>
                        <h1>Execution Summary Report</h1>
                        <p class="subtitle">${DATE} · ${START_TIME} - ${END_TIME} · ${TOTAL_TIME}</p>
                      </div>
                    </div>
                    <button type="button" id="themeToggle" class="theme-toggle" aria-label="Toggle dark or light color theme">Toggle Theme</button>
                  </div>
                </header>
                <main class="report-main" role="main">
                  <section class="panel" aria-labelledby="kpi-heading">
                    <h2 id="kpi-heading">Run Telemetry &amp; Quality Signals</h2>
                    <div class="kpi-strip" style="margin-top:12px;">
                      <div class="kpi-card">
                        <div class="metric-label">Case Pass Rate</div>
                        <div class="donut-row">
                          <div class="donut-sm" role="img" aria-label="${CASES_PASSED} passed, ${CASES_FAILED} failed, ${CASES_SKIPPED} skipped of ${CASES_TOTAL}"></div>
                          <div>
                            <div class="metric-value">${CASES_PASSED_PERCENTAGE}%</div>
                            <div class="kpi-sub">${CASES_PASSED} pass · ${CASES_FAILED} fail · ${CASES_SKIPPED} skip (${CASES_TOTAL})</div>
                          </div>
                        </div>
                      </div>
                      <div class="kpi-card">
                        <div class="metric-label">Validations</div>
                        <div class="donut-row">
                          <div class="validation-donut-sm" role="img" aria-label="${VALIDATION_PASSED} of ${VALIDATION_TOTAL} validations passed"></div>
                          <div>
                            <div class="metric-value">${VALIDATION_PASSED_PERCENTAGE}%</div>
                            <div class="kpi-sub">${VALIDATION_PASSED} pass · ${VALIDATION_FAILED} fail (${VALIDATION_TOTAL})</div>
                          </div>
                        </div>
                      </div>
                      <div class="kpi-card">
                        <div class="metric-label">Duration &amp; Latency</div>
                        <div class="metric-value">${DURATION_P95}</div>
                        <div class="kpi-sub">p95 · p50 ${DURATION_P50} · total ${TOTAL_TIME}</div>
                      </div>
                      <div class="kpi-card">
                        <div class="metric-label">Failure Signals</div>
                        <div class="metric-value">${NO_OPEN_ISSUES_FAILED} <span class="kpi-sub">new</span></div>
                        <div class="kpi-sub">${OPEN_ISSUES_FAILED} known issue · ${OPEN_ISSUES_PASSED} passed w/ open issue</div>
                      </div>
                      <div class="kpi-card">
                        <div class="metric-label">Healed Locators</div>
                        <div class="metric-value"><a href="#healed-panel">${HEALED_COUNT}</a></div>
                        <div class="kpi-sub">${HEALED_ACTION_LABEL}</div>
                      </div>
                    </div>
                  </section>
                  <section class="panel" aria-labelledby="cases-heading">
                    <div style="display:flex;align-items:center;justify-content:space-between;flex-wrap:wrap;gap:10px;margin-bottom:10px;">
                      <h2 id="cases-heading">Test Case Explorer &amp; Forensics</h2>
                      <div style="display:flex;gap:8px;flex-wrap:wrap;align-items:center;">
                        ${ALLURE_LINK_HTML}
                        ${BATCH_RERUN_HTML}
                      </div>
                    </div>
                    <nav class="pill-row" aria-label="Quick status filters">
                      <button type="button" class="filter-pill active" data-pill-status="">All (${CASES_TOTAL})</button>
                      <button type="button" class="filter-pill" data-pill-status="PASSED">Passed (${CASES_PASSED})</button>
                      <button type="button" class="filter-pill" data-pill-status="FAILED">Failed (${CASES_FAILED})</button>
                      <button type="button" class="filter-pill" data-pill-status="SKIPPED">Skipped (${CASES_SKIPPED})</button>
                      <button type="button" class="filter-pill" data-pill-healed="true">Healed (${HEALED_CASE_COUNT})</button>
                    </nav>
                    <div class="toolbar">
                      <label for="search" class="visually-hidden">Search test cases</label>
                      <input id="search" type="search" placeholder="Search suite, test case, cause, or error..." style="flex:1 1 240px;">
                      <label for="searchDropDown" class="visually-hidden">Filter by status</label>
                      <select id="searchDropDown" aria-label="Filter by status">
                        <option value="">All statuses</option>
                        <option value="${PASSED_DROPDOWN_OPTION}">${PASSED_DROPDOWN_OPTION}</option>
                        <option value="${FAILED_DROPDOWN_OPTION}">${FAILED_DROPDOWN_OPTION}</option>
                        <option value="${SKIPPED_DROPDOWN_OPTION}">${SKIPPED_DROPDOWN_OPTION}</option>
                      </select>
                      <label for="causeFilter" class="visually-hidden">Filter by root cause</label>
                      <select id="causeFilter" aria-label="Filter by root cause">
                        <option value="">All causes</option>
                        ${CAUSE_OPTIONS}
                      </select>
                      <span id="visibleCount" class="kpi-sub" role="status" aria-live="polite">Showing ${CASES_TOTAL} of ${CASES_TOTAL}</span>
                    </div>
                    <div class="table-wrap">
                      <table id="casesTable">
                        <thead>
                          <tr>
                            <th class="sortable-th" style="width:52px;" data-sort="id">ID ↕</th>
                            <th class="sortable-th" style="width:16%;" data-sort="suite">Suite ↕</th>
                            <th style="width:30%;">Test Case &amp; Forensics</th>
                            <th class="sortable-th" style="width:90px;" data-sort="duration">Duration ↕</th>
                            <th class="sortable-th" style="width:104px;" data-sort="status">Status ↕</th>
                            <th style="width:176px;">Cause</th>
                            <th style="width:88px;">Issue</th>
                          </tr>
                        </thead>
                        <tbody id="table">${CASES_DETAILS}</tbody>
                      </table>
                    </div>
                  </section>
                  ${HEALED_LOCATORS_SECTION}
                  <p class="muted">Offline self-contained <strong>SHAFT Engine</strong> report by <a href="https://www.automatest.org/" target="_blank" rel="noopener">Automatest</a> (JSON/Markdown sidecars: <code>execution-summary.json</code>, <code>execution-summary.md</code>). Visit <a href="https://shafthq.github.io/" target="_blank" rel="noopener">SHAFT's user guide</a>.</p>
                </main>
              </div>
              <script>
                (function () {
                  var root = document.documentElement;
                  var toggle = document.getElementById('themeToggle');
                  try {
                    var savedTheme = localStorage.getItem('shaft-report-theme');
                    if (savedTheme === 'dark' || savedTheme === 'light') { root.setAttribute('data-theme', savedTheme); }
                  } catch (e) {}
                  if (toggle) {
                    toggle.addEventListener('click', function () {
                      var current = root.getAttribute('data-theme');
                      var next = current === 'dark' ? 'light' : 'dark';
                      root.setAttribute('data-theme', next);
                      try { localStorage.setItem('shaft-report-theme', next); } catch (e) {}
                    });
                  }
                })();
                var activePillHealed = false;
                function filterCases() {
                  var text = (document.getElementById('search').value || '').toLowerCase();
                  var status = (document.getElementById('searchDropDown').value || '').toUpperCase();
                  var causeEl = document.getElementById('causeFilter');
                  var cause = causeEl ? (causeEl.value || '') : '';
                  var rows = document.querySelectorAll('#table tr.case-row');
                  var shown = 0;
                  rows.forEach(function (row) {
                    var rowText = row.textContent.toLowerCase();
                    var rowStatus = (row.getAttribute('data-status') || '').toUpperCase();
                    var rowCause = row.getAttribute('data-cause') || '';
                    var rowHealed = row.getAttribute('data-healed') === 'true';
                    var statusOk = !status || status.indexOf(rowStatus) !== -1 || rowStatus.indexOf(status) !== -1 || (status.indexOf('PASSED') !== -1 && rowStatus === 'RETRIED_PASSED') || row.textContent.indexOf(document.getElementById('searchDropDown').value) !== -1;
                    var causeOk = !cause || rowCause === cause;
                    var healedOk = !activePillHealed || rowHealed;
                    var visible = rowText.indexOf(text) !== -1 && statusOk && causeOk && healedOk;
                    row.classList.toggle('case-hidden', !visible);
                    if (visible) { shown++; }
                  });
                  var counter = document.getElementById('visibleCount');
                  if (counter) { counter.textContent = 'Showing ' + shown + ' of ' + rows.length; }
                }
                document.getElementById('search').addEventListener('input', filterCases);
                document.getElementById('searchDropDown').addEventListener('change', function () {
                  activePillHealed = false;
                  syncPillHighlight(this.value);
                  filterCases();
                });
                if (document.getElementById('causeFilter')) {
                  document.getElementById('causeFilter').addEventListener('change', filterCases);
                }
                function syncPillHighlight(statusVal) {
                  document.querySelectorAll('.filter-pill').forEach(function (pill) {
                    var ps = pill.getAttribute('data-pill-status');
                    var ph = pill.getAttribute('data-pill-healed') === 'true';
                    var active = (activePillHealed && ph) || (!activePillHealed && ps !== null && ((ps === '' && !statusVal) || (ps !== '' && statusVal.indexOf(ps) !== -1)));
                    pill.classList.toggle('active', active);
                  });
                }
                document.querySelectorAll('.filter-pill').forEach(function (pill) {
                  pill.addEventListener('click', function () {
                    var ph = pill.getAttribute('data-pill-healed') === 'true';
                    var dd = document.getElementById('searchDropDown');
                    if (ph) {
                      activePillHealed = !activePillHealed;
                      if (dd) { dd.value = ''; }
                    } else {
                      activePillHealed = false;
                      var ps = pill.getAttribute('data-pill-status') || '';
                      if (dd) {
                        var match = '';
                        for (var i = 0; i < dd.options.length; i++) {
                          if (ps && dd.options[i].value.indexOf(ps) !== -1) { match = dd.options[i].value; break; }
                        }
                        dd.value = ps ? match : '';
                      }
                    }
                    syncPillHighlight(dd ? dd.value : '');
                    filterCases();
                  });
                });
                var sortDir = {};
                document.querySelectorAll('.sortable-th').forEach(function (th) {
                  th.addEventListener('click', function () {
                    var key = th.getAttribute('data-sort');
                    var dir = sortDir[key] = -(sortDir[key] || -1);
                    var tbody = document.getElementById('table');
                    var rows = Array.prototype.slice.call(tbody.querySelectorAll('tr.case-row'));
                    rows.sort(function (a, b) {
                      if (key === 'id' || key === 'duration') {
                        var na = Number(a.getAttribute('data-' + key) || 0);
                        var nb = Number(b.getAttribute('data-' + key) || 0);
                        return (na - nb) * dir;
                      }
                      var va = (a.getAttribute('data-' + key) || '').toLowerCase();
                      var vb = (b.getAttribute('data-' + key) || '').toLowerCase();
                      return va.localeCompare(vb) * dir;
                    });
                    rows.forEach(function (r) { tbody.appendChild(r); });
                  });
                });
                function shaftCopy(text, btn) {
                  if (navigator.clipboard && navigator.clipboard.writeText) {
                    navigator.clipboard.writeText(text).then(function () { flashCopy(btn); }, function () { fallbackCopy(text, btn); });
                  } else { fallbackCopy(text, btn); }
                }
                function fallbackCopy(text, btn) {
                  var ta = document.createElement('textarea');
                  ta.value = text;
                  document.body.appendChild(ta);
                  ta.select();
                  try { document.execCommand('copy'); flashCopy(btn); } catch (e) {}
                  document.body.removeChild(ta);
                }
                function flashCopy(btn) {
                  if (!btn) { return; }
                  var prev = btn.textContent;
                  btn.textContent = 'Copied!';
                  setTimeout(function () { btn.textContent = prev; }, 1200);
                }
              </script>
            </body>
            </html>
            """),
    EXECUTION_SUMMARY_DETAILS_FORMAT("<tr class=\"case-row\" data-id=\"%d\" data-suite=\"%s\" data-duration=\"%d\" data-status=\"%s\" data-cause=\"%s\" data-healed=\"%s\"><td>%d</td><td>%s</td><td>%s%s</td><td>%s</td><td><span class=\"status-chip %s\">%s</span></td><td>%s</td><td>%s</td></tr>");

    private final String value;

    HTMLHelper(String type) {
        this.value = type;
    }
}
