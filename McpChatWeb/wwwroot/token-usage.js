// Token usage tab: what the AI providers reported, per run, per agent and over time.
// Every number shown as tokens comes from the provider; calls without a reported count are counted and
// shown apart (their text size in characters), never estimated into tokens.

class TokenUsageView {
  constructor(rootId) {
    this.rootId = rootId;
    this.window = '7d';
    this.period = 'day';
    this.runId = null;
    this.sort = { key: 'lastCallAt', dir: -1 };
    this.data = null;
    this.error = null;
    this.loading = false;
    this.timer = null;
    this.controller = null;
    this.active = false;
    this.refreshSeconds = 15;
    try {
      const saved = JSON.parse(sessionStorage.getItem('token-usage-view') || 'null');
      if (saved && TokenUsageView.windows.some(w => w.id === saved.window)) this.window = saved.window;
      if (saved && ['hour', 'day', 'week'].includes(saved.period)) this.period = saved.period;
    } catch { /* Storage is optional. */ }
    document.addEventListener('visibilitychange', () => {
      if (!this.active) return;
      if (document.hidden) this.cancel();
      else if (this.visible) this.loadAndRender();
    });
  }

  static windows = [
    { id: '24h', label: 'Last 24 hours' },
    { id: '7d', label: 'Last 7 days' },
    { id: '30d', label: 'Last 30 days' },
    { id: '90d', label: 'Last 90 days' },
    { id: 'all', label: 'All time' },
  ];

  static periods = {
    hour: { label: 'Hour', range: 'last 48 hours' },
    day: { label: 'Day', range: 'last 30 days' },
    week: { label: 'Week', range: 'last 12 weeks, weeks start Monday' },
  };

  get root() { return document.getElementById(this.rootId); }

  get visible() {
    const panel = document.getElementById('token-usage-container');
    return this.active && !document.hidden && !!panel && panel.style.display !== 'none';
  }

  deactivate() {
    this.active = false;
    this.cancel();
  }

  cancel() {
    if (this.timer) clearTimeout(this.timer);
    this.timer = null;
    this.controller?.abort();
    this.controller = null;
  }

  url() {
    const params = new URLSearchParams({ window: this.window, tzOffsetMinutes: String(-new Date().getTimezoneOffset()) });
    if (this.runId) params.set('runId', this.runId);
    return `/api/token-usage?${params}`;
  }

  async loadAndRender() {
    this.active = true;
    this.cancel();
    if (!this.visible) return;
    const controller = this.controller = new AbortController();
    this.loading = true;
    if (!this.data) this.render();
    try {
      const resp = await fetch(this.url(), { signal: controller.signal });
      if (!resp.ok) throw new Error(`The server answered ${resp.status}.`);
      const data = await resp.json();
      if (controller.signal.aborted) return;
      this.data = data;
      this.error = null;
    } catch (e) {
      if (controller.signal.aborted) return;
      this.error = e?.message || String(e);
    }
    this.loading = false;
    this.render();
    // Only a run that is still going changes the numbers, so only then refresh by itself.
    if (this.data?.anyRunning && this.visible)
      this.timer = setTimeout(() => this.loadAndRender(), this.refreshSeconds * 1000);
  }

  save() {
    try { sessionStorage.setItem('token-usage-view', JSON.stringify({ window: this.window, period: this.period })); }
    catch { /* Storage is optional. */ }
  }

  // ── actions (delegated from the root) ────────────────────────────────────

  normalizeRunId(id) {
    const text = String(id || '');
    if (!text.startsWith('teach:')) return text;
    const rest = text.slice('teach:'.length);
    return rest ? (rest.startsWith('teach-') ? rest : 'teach-' + rest) : 'teach';
  }

  selectRun(runId) {
    this.runId = runId ? this.normalizeRunId(runId) : null;
    return this.loadAndRender();
  }

  openAiLoop(runId) {
    const id = this.normalizeRunId(runId);
    if (!id) return;
    if (typeof window.switchDashboard === 'function') window.switchDashboard('ailoop');
    if (window.aiLoopView) {
      if (window.aiLoopView.area !== 'all') window.aiLoopView.area = 'all';
      window.aiLoopView.select(id);
    }
  }

  handle(target) {
    const el = target?.closest?.('[data-tku]');
    if (!el) return;
    const action = el.dataset.tku;
    if (action === 'refresh') this.loadAndRender();
    else if (action === 'period') { this.period = el.dataset.value; this.save(); this.render(); }
    else if (action === 'run') {
      const next = this.normalizeRunId(el.dataset.value);
      this.runId = next === this.runId ? null : next;
      this.loadAndRender();
    }
    else if (action === 'ai-loop') this.openAiLoop(el.dataset.value);
    else if (action === 'all-runs') { this.runId = null; this.loadAndRender(); }
    else if (action === 'sort') {
      const key = el.dataset.value;
      this.sort = { key, dir: this.sort.key === key ? -this.sort.dir : (key === 'runId' || key === 'kind' ? 1 : -1) };
      this.render();
    }
  }

  setWindow(value) {
    if (!TokenUsageView.windows.some(w => w.id === value)) return;
    this.window = value;
    this.save();
    this.loadAndRender();
  }

  // ── formatting ───────────────────────────────────────────────────────────

  esc(value) {
    return String(value ?? '').replace(/[&<>"']/g, c => ({ '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;' }[c]));
  }

  num(value) {
    return value === null || value === undefined ? '—' : Number(value).toLocaleString('en-US');
  }

  short(value) {
    if (value === null || value === undefined) return '—';
    const n = Number(value);
    if (Math.abs(n) >= 1e9) return `${(n / 1e9).toFixed(1)}B`;
    if (Math.abs(n) >= 1e6) return `${(n / 1e6).toFixed(1)}M`;
    if (Math.abs(n) >= 1e4) return `${(n / 1e3).toFixed(1)}k`;
    return n.toLocaleString('en-US');
  }

  decimal(value, digits = 2) {
    return value === null || value === undefined ? '—' : Number(value).toLocaleString('en-US', { maximumFractionDigits: digits });
  }

  when(iso) {
    if (!iso) return '—';
    const d = new Date(iso);
    return Number.isNaN(d.getTime()) ? '—' : d.toLocaleString(undefined, { dateStyle: 'medium', timeStyle: 'short' });
  }

  bucketLabel(iso, period, long = false) {
    const d = new Date(iso);
    if (period === 'hour') {
      const time = d.toLocaleTimeString(undefined, { hour: '2-digit', minute: '2-digit' });
      return long ? `${d.toLocaleDateString(undefined, { weekday: 'short', day: 'numeric', month: 'short' })} ${time}` : time;
    }
    const date = d.toLocaleDateString(undefined, { day: 'numeric', month: 'short' });
    if (period === 'week') return long ? `Week starting ${d.toLocaleDateString(undefined, { weekday: 'short', day: 'numeric', month: 'short' })}` : date;
    return long ? d.toLocaleDateString(undefined, { weekday: 'short', day: 'numeric', month: 'short', year: 'numeric' }) : date;
  }

  runLabel(run) {
    const id = String(run.runId);
    if (run.kind === 'conversion') return `Run ${id}`;
    if (run.kind === 'teach') {
      const clean = this.normalizeRunId(id);
      return clean === 'teach' ? 'Teach parser' : `Teach parser ${clean}`;
    }
    if (run.kind === 'chat') return 'Portal chat';
    if (run.kind === 'prompt-studio') return 'Prompt Studio';
    return id;
  }

  // Conversion runs write a readable name; teach-parser writes the configured service type. The OpenAI client
  // library reports "openai" for Azure OpenAI too, so that lowercase value is shown as it is.
  static services = {
    azureopenai: 'Azure OpenAI', 'azure openai': 'Azure OpenAI',
    githubcopilot: 'GitHub Copilot', githubcopilotsdk: 'GitHub Copilot', 'github copilot': 'GitHub Copilot',
  };

  serviceLabel(raw) {
    const value = String(raw ?? '').trim();
    if (!value) return 'not recorded';
    if (value === 'OpenAI') return 'OpenAI';
    return TokenUsageView.services[value.toLowerCase()] || value;
  }

  // "Azure OpenAI · gpt-4o"; records from before the service was written say "not recorded".
  serviceAndModels(row) {
    const services = [...new Set((row.providers || []).map(p => this.serviceLabel(p)))];
    const models = (row.models || []).join(', ');
    return `${services.length ? services.join(', ') : 'not recorded'}${models ? ` · ${models}` : ''}`;
  }

  static areas = { parser: 'Parser', code: 'Code', portal: 'Portal', other: 'Other' };

  kindLabel(kind) {
    return { conversion: 'Conversion', teach: 'Teach parser', chat: 'Chat', 'prompt-studio': 'Prompt Studio' }[kind] || kind;
  }

  // ── rendering ────────────────────────────────────────────────────────────

  render() {
    const root = this.root;
    if (!root) return;
    root.onclick = e => this.handle(e.target);
    root.onchange = e => { if (e.target?.dataset?.tku === 'window') this.setWindow(e.target.value); };
    root.onkeydown = e => { if (e.key === 'Enter' && e.target?.dataset?.tku === 'run') this.handle(e.target); };
    const d = this.data;
    root.innerHTML = `<div class="tku">
      ${this.renderHeader()}
      ${this.error ? `<p class="tku-error" role="alert">Could not load token usage: ${this.esc(this.error)}</p>` : ''}
      ${!d ? `<p class="tku-dim">${this.loading ? 'Loading…' : ''}</p>` : this.renderBody(d)}
    </div>`;
  }

  renderHeader() {
    const d = this.data;
    const options = TokenUsageView.windows.map(w =>
      `<option value="${w.id}"${w.id === this.window ? ' selected' : ''}>${w.label}</option>`).join('');
    return `<div class="tku-header">
      <div>
        <h2 class="tku-title">Token usage</h2>
        <p class="tku-dim">Tokens as reported by the AI provider. Calls without a reported count are listed apart and never guessed.</p>
      </div>
      <div class="tku-controls">
        <label class="tku-dim">Period <select data-tku="window" aria-label="Period">${options}</select></label>
        <button type="button" class="tku-btn" data-tku="refresh">↻ Refresh</button>
        ${d ? `<span class="tku-dim tku-updated">${d.anyRunning ? '<span class="tku-live">● run in progress</span> · ' : ''}updated ${this.esc(this.when(d.generatedAt))}</span>` : ''}
      </div>
    </div>`;
  }

  renderBody(d) {
    const t = d.totals || {};
    const normalizedFilter = this.runId ? this.normalizeRunId(this.runId) : null;
    const selected = normalizedFilter && ((d.byRun || []).find(r => this.normalizeRunId(r.runId) === normalizedFilter)
      || { runId: normalizedFilter, kind: /^[0-9]+$/.test(normalizedFilter) ? 'conversion' : (normalizedFilter.startsWith('teach-') || normalizedFilter === 'teach') ? 'teach' : normalizedFilter.split(':')[0] });
    const canOpenAiLoop = selected && (selected.kind === 'conversion' || (selected.kind === 'teach' && selected.runId !== 'teach'));
    const filter = selected ? `<div class="tku-filter">Showing <strong>${this.esc(this.runLabel(selected))}</strong>
      ${canOpenAiLoop ? `<button type="button" class="tku-btn tku-btn-small" data-tku="ai-loop" data-value="${this.esc(selected.runId)}">Open in AI Loop</button>` : ''}
      <button type="button" class="tku-btn tku-btn-small" data-tku="all-runs">Show all runs</button></div>` : '';
    if (!t.calls && !(d.buckets?.day || []).some(b => b.calls > 0)) {
      return `${filter}<div class="tku-empty">
        <p><strong>No AI calls recorded${this.runId ? ' for this run' : ''} yet.</strong></p>
        <p class="tku-dim">Token counts appear here once a conversion run, the teach parser, the portal chat or Prompt Studio calls a model.</p>
      </div>`;
    }
    return `${filter}
      ${this.renderCoverage(d)}
      ${this.renderCards(d)}
      ${this.renderAreas(d)}
      ${this.renderChart(d)}
      ${t.calls ? this.renderRuns(d) + this.renderAgents(d) : `<div class="tku-empty"><p>No AI calls in this period.${d.lastCallAt ? ` The last one was on ${this.esc(this.when(d.lastCallAt))}; pick a longer period to see it.` : ''}</p></div>`}`;
  }

  // "1 call was" / "2 calls were": the coverage notes are read as plain sentences.
  calls(n, singular, plural) {
    return `${this.num(n)} ${n === 1 ? singular : plural}`;
  }

  // Calls with an unknown count, calls the provider rejected before the model ran (known to use no tokens)
  // and prompts never sent are told apart, so a rejected prompt never reads as lost usage data.
  renderCoverage(d) {
    const c = d.coverage || {};
    const notes = [];
    if (c.callsWithoutTokens) {
      const parts = [];
      if (c.fromOlderVersions)
        parts.push(`${this.num(c.fromOlderVersions)} come from runs recorded before this version, when the Copilot usage event was not saved.`);
      if (c.failedBeforeAnswer)
        parts.push(`${this.calls(c.failedBeforeAnswer, 'call', 'calls')} failed before an answer came back, so there is no count.`);
      if (c.noCountReported)
        parts.push(`${this.calls(c.noCountReported, 'call', 'calls')} got an answer but the provider sent no count.`);
      notes.push(`<div class="tku-banner" role="note">
      <strong>${this.num(c.callsWithoutTokens)} of ${this.num(d.totals?.calls)} calls have no token count.</strong>
      ${parts.map(p => this.esc(p)).join(' ')}
      They are left out of the token totals, not counted as zero. Their text size was
      ${this.esc(this.num(c.promptCharsWithoutTokens))} characters sent and ${this.esc(this.num(c.responseCharsWithoutTokens))} characters received
      (characters, not tokens).
    </div>`);
    }
    const plain = [];
    if (c.rejectedBeforeModel)
      plain.push(`${this.calls(c.rejectedBeforeModel, 'call was', 'calls were')} rejected before the model ran (prompt too large), so ${c.rejectedBeforeModel === 1 ? 'it' : 'they'} used no tokens.`);
    if (c.notSent)
      plain.push(`${this.calls(c.notSent, 'prompt was', 'prompts were')} not sent because ${c.notSent === 1 ? 'it was' : 'they were'} too large for the model; ${c.notSent === 1 ? 'it is' : 'they are'} not counted as ${c.notSent === 1 ? 'a call' : 'calls'}.`);
    if (plain.length)
      notes.push(`<div class="tku-note" role="note">${plain.map(p => this.esc(p)).join(' ')}</div>`);
    return notes.join('');
  }

  renderCards(d) {
    const t = d.totals || {};
    const card = (label, value, detail, title) =>
      `<div class="tku-card"${title ? ` title="${this.esc(title)}"` : ''}><div class="tku-card-label">${this.esc(label)}</div>
        <div class="tku-card-value">${this.esc(value)}</div><div class="tku-card-detail">${detail}</div></div>`;
    const cards = [
      t.callsWithTokens
        ? card('Total tokens', this.short(t.totalTokens),
          `${this.esc(this.short(t.inputTokens))} in · ${this.esc(this.short(t.outputTokens))} out`, `${this.num(t.totalTokens)} tokens`)
        : card('Total tokens', '—', 'no call reported a count'),
      card('Calls', this.num(t.calls), `${this.esc(this.num(t.callsWithTokens))} of ${this.esc(this.num(t.calls))} reported tokens${
        t.rejectedCalls ? ` · ${this.esc(this.num(t.rejectedCalls))} rejected before the model ran` : ''}`),
    ];
    if (t.cacheReadTokens !== null && t.cacheReadTokens !== undefined)
      cards.push(card('Read from cache', this.short(t.cacheReadTokens), 'input tokens the provider served from its cache',
        `${this.num(t.cacheReadTokens)} tokens (part of the input)`));
    if (t.reasoningTokens)
      cards.push(card('Reasoning', this.short(t.reasoningTokens), 'output tokens spent thinking', `${this.num(t.reasoningTokens)} tokens (part of the output)`));
    if (t.cost !== null && t.cost !== undefined)
      cards.push(card('Copilot requests', this.decimal(t.cost), `premium request multiplier, ${this.esc(this.num(t.costCalls))} calls`,
        'Sum of the model multiplier GitHub Copilot reported per call'));
    if (t.aiCredits !== null && t.aiCredits !== undefined)
      cards.push(card('AI credits', this.decimal(t.aiCredits, 4), `${this.esc(this.num(t.aiCreditsCalls))} calls reported billing`,
        'Copilot AI credits as reported by the service'));
    return `<div class="tku-cards">${cards.join('')}</div>`;
  }

  renderAreas(d) {
    const areas = d.byArea || [];
    if (!areas.length) return '';
    const parts = areas.map(a => `<span><strong>${this.esc(TokenUsageView.areas[a.area] || a.area)}</strong>
      ${this.esc(this.num(a.calls))} calls · ${a.callsWithTokens ? `${this.esc(this.short(a.totalTokens))} tokens` : 'no token count'}</span>`);
    return `<div class="tku-areas" title="Parser: teach-parser. Code: conversion runs. Portal: portal chat and Prompt Studio.">${parts.join('')}</div>`;
  }

  renderChart(d) {
    const period = this.period;
    const buckets = d.buckets?.[period] || [];
    const toggle = Object.entries(TokenUsageView.periods).map(([id, p]) =>
      `<button type="button" class="tku-seg${id === period ? ' active' : ''}" data-tku="period" data-value="${id}" aria-pressed="${id === period}">${p.label}</button>`).join('');
    const max = Math.max(0, ...buckets.map(b => (b.inputTokens || 0) + (b.outputTokens || 0)));
    const W = 900, H = 220, top = 12, bottom = 28, left = 56, right = 8;
    const plotH = H - top - bottom, plotW = W - left - right;
    const slot = buckets.length ? plotW / buckets.length : plotW;
    const barW = Math.max(2, slot * 0.7);
    const y = v => top + plotH - (max ? (v / max) * plotH : 0);
    const labelEvery = Math.max(1, Math.ceil(buckets.length / 12));
    const bars = buckets.map((b, i) => {
      const x = left + i * slot + (slot - barW) / 2;
      const input = b.inputTokens || 0, output = b.outputTokens || 0;
      const apart = [b.callsWithoutTokens ? `${this.num(b.callsWithoutTokens)} without a token count` : '',
        b.rejectedCalls ? `${this.num(b.rejectedCalls)} rejected before the model ran, no tokens used` : ''].filter(Boolean);
      const tip = `${this.bucketLabel(b.start, period, true)}\nInput: ${this.num(input)} tokens\nOutput: ${this.num(output)} tokens\nCalls: ${this.num(b.calls)}${apart.length ? ` (${apart.join(', ')})` : ''}`;
      const inputTop = y(input), outputTop = y(input + output);
      // Under the bar: orange for an unknown count; grey after it for a rejected call, which used no tokens.
      const missingW = b.callsWithoutTokens > 0 && b.rejectedCalls > 0 ? barW / 2 : barW;
      const missing = (b.callsWithoutTokens > 0
        ? `<rect class="tku-bar-missing" x="${x.toFixed(1)}" y="${(top + plotH + 2).toFixed(1)}" width="${missingW.toFixed(1)}" height="3"></rect>` : '')
        + (b.rejectedCalls > 0
          ? `<rect class="tku-bar-rejected" x="${(x + barW - missingW).toFixed(1)}" y="${(top + plotH + 2).toFixed(1)}" width="${missingW.toFixed(1)}" height="3"></rect>` : '');
      const label = i % labelEvery === 0
        ? `<text class="tku-axis" x="${(x + barW / 2).toFixed(1)}" y="${H - 8}" text-anchor="middle">${this.esc(this.bucketLabel(b.start, period))}</text>` : '';
      return `<g class="tku-bar"><title>${this.esc(tip)}</title>
        <rect class="tku-hit" x="${(left + i * slot).toFixed(1)}" y="${top}" width="${slot.toFixed(1)}" height="${plotH}"></rect>
        ${input ? `<rect class="tku-bar-in" x="${x.toFixed(1)}" y="${inputTop.toFixed(1)}" width="${barW.toFixed(1)}" height="${(top + plotH - inputTop).toFixed(1)}"></rect>` : ''}
        ${output ? `<rect class="tku-bar-out" x="${x.toFixed(1)}" y="${outputTop.toFixed(1)}" width="${barW.toFixed(1)}" height="${(inputTop - outputTop).toFixed(1)}"></rect>` : ''}
        ${missing}${label}</g>`;
    }).join('');
    const grid = [0, 0.5, 1].map(f => `<line class="tku-grid" x1="${left}" x2="${W - right}" y1="${y(max * f).toFixed(1)}" y2="${y(max * f).toFixed(1)}"></line>
      <text class="tku-axis" x="${left - 6}" y="${(y(max * f) + 4).toFixed(1)}" text-anchor="end">${this.esc(this.short(Math.round(max * f)))}</text>`).join('');
    const empty = max ? '' : `<text class="tku-chart-note" x="${left + plotW / 2}" y="${top + plotH / 2}" text-anchor="middle">${
      buckets.some(b => b.calls) ? 'No reported token counts in this range (orange marks: calls without a count; grey: rejected before the model ran)' : 'No AI calls in this range'}</text>`;
    return `<section class="tku-section">
      <div class="tku-section-head"><h3>Tokens per ${period} <span class="tku-dim">(${this.esc(TokenUsageView.periods[period].range)}${this.runId ? ', this run' : ', all runs'})</span></h3>
        <div class="tku-segs" role="group" aria-label="Group by">${toggle}</div></div>
      <svg class="tku-chart" viewBox="0 0 ${W} ${H}" role="img" aria-label="Input and output tokens per ${period}">${grid}${bars}${empty}</svg>
      <div class="tku-legend"><span><i class="tku-sw tku-sw-in"></i>Input</span><span><i class="tku-sw tku-sw-out"></i>Output</span>
        <span><i class="tku-sw tku-sw-missing"></i>Calls without a token count</span>
        <span><i class="tku-sw tku-sw-rejected"></i>Rejected before the model ran (no tokens used)</span><span class="tku-dim">Hover a bar for the numbers.</span></div>
    </section>`;
  }

  sortedRuns(runs) {
    const { key, dir } = this.sort;
    const value = r => key === 'runId' ? this.runLabel(r) : r[key];
    return [...runs].sort((a, b) => {
      const va = value(a), vb = value(b);
      if (va === vb) return 0;
      if (va === null || va === undefined) return 1;
      if (vb === null || vb === undefined) return -1;
      return (va > vb ? 1 : -1) * dir;
    });
  }

  renderRuns(d) {
    const runs = d.byRun || [];
    if (!runs.length) return '';
    const th = (key, label, cls = '') =>
      `<th class="${cls}"><button type="button" class="tku-sort" data-tku="sort" data-value="${key}">${label}${this.sort.key === key ? (this.sort.dir > 0 ? ' ▲' : ' ▼') : ''}</button></th>`;
    const rows = this.sortedRuns(runs).map(r => `<tr class="tku-row${this.normalizeRunId(r.runId) === this.runId ? ' selected' : ''}" data-tku="run" data-value="${this.esc(this.normalizeRunId(r.runId))}" tabindex="0" title="Show only this run">
        <td>${this.esc(this.runLabel(r))}</td>
        <td>${this.esc(this.kindLabel(r.kind))}</td>
        <td><span class="tku-status tku-status-${this.esc(String(r.status).replace(/[^a-z-]/g, ''))}">${this.esc(r.status === 'recorded' ? '—' : r.status)}</span></td>
        <td>${this.esc(this.when(r.startedAt))}</td>
        <td>${this.esc(r.targetLanguage || '—')}</td>
        <td class="tku-models">${this.esc(this.serviceAndModels(r))}</td>
        <td class="num">${this.num(r.calls)}</td>
        <td class="num">${r.callsWithTokens ? this.num(r.inputTokens) : '—'}</td>
        <td class="num">${r.callsWithTokens ? this.num(r.outputTokens) : '—'}</td>
        <td class="num"><strong>${r.callsWithTokens ? this.num(r.totalTokens) : '—'}</strong></td>
        <td class="num">${r.callsWithoutTokens ? `<span class="tku-warn">${this.num(r.callsWithoutTokens)}</span>` : '0'}${
          r.rejectedCalls ? ` <span class="tku-dim" title="Rejected before the model ran (prompt too large); no tokens used">+${this.num(r.rejectedCalls)} rejected</span>` : ''}</td>
      </tr>`).join('');
    return `<section class="tku-section">
      <div class="tku-section-head"><h3>Runs <span class="tku-dim">(click a run to see only its agents and chart)</span></h3></div>
      <div class="tku-table-wrap"><table class="tku-table">
        <thead><tr>${th('runId', 'Run')}${th('kind', 'Kind')}${th('status', 'Status')}${th('startedAt', 'Started')}${th('targetLanguage', 'Language')}<th>AI service · models</th>
          ${th('calls', 'Calls', 'num')}${th('inputTokens', 'Input', 'num')}${th('outputTokens', 'Output', 'num')}${th('totalTokens', 'Total', 'num')}${th('callsWithoutTokens', 'No count', 'num')}</tr></thead>
        <tbody>${rows}</tbody></table></div>
    </section>`;
  }

  renderAgents(d) {
    const agents = d.byAgent || [];
    if (!agents.length) return '';
    const rows = agents.map(a => `<tr>
        <td>${this.esc(a.agent)}</td>
        <td class="num">${this.num(a.calls)}${a.callsWithoutTokens ? ` <span class="tku-warn" title="Calls without a token count">(${this.num(a.callsWithoutTokens)} no count)</span>` : ''}${
          a.rejectedCalls ? ` <span class="tku-dim" title="Rejected before the model ran (prompt too large)">(${this.num(a.rejectedCalls)} rejected, no tokens used)</span>` : ''}</td>
        <td class="num">${a.callsWithTokens ? this.num(a.inputTokens) : '—'}</td>
        <td class="num">${a.callsWithTokens ? this.num(a.outputTokens) : '—'}</td>
        <td class="num"><strong>${a.callsWithTokens ? this.num(a.totalTokens) : '—'}</strong></td>
        <td class="num">${a.mean === null || a.mean === undefined ? '—' : this.num(Math.round(a.mean))}</td>
        <td class="num">${this.num(a.p50)}</td>
        <td class="num">${this.num(a.p95)}</td>
        <td class="num">${this.num(a.max)}</td>
        <td class="tku-models">${this.esc(this.serviceAndModels(a))}</td>
      </tr>`).join('');
    return `<section class="tku-section">
      <div class="tku-section-head"><h3>Agents <span class="tku-dim">(mean, p50, p95 and max are tokens per call, over calls that reported tokens)</span></h3></div>
      <div class="tku-table-wrap"><table class="tku-table">
        <thead><tr><th>Agent</th><th class="num">Calls</th><th class="num">Input</th><th class="num">Output</th><th class="num">Total</th>
          <th class="num">Mean</th><th class="num">p50</th><th class="num">p95</th><th class="num">Max</th><th>AI service · models</th></tr></thead>
        <tbody>${rows}</tbody></table></div>
    </section>`;
  }
}

window.TokenUsageView = TokenUsageView;
