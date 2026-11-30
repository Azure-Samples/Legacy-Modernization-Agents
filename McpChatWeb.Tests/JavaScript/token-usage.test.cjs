const { test } = require('node:test');
const assert = require('node:assert/strict');
const { readFileSync } = require('node:fs');
const { join } = require('node:path');
const vm = require('node:vm');

const source = readFileSync(join(__dirname, '../../McpChatWeb/wwwroot/token-usage.js'), 'utf8');
const flush = () => new Promise(resolve => setImmediate(resolve));

const bucket = (start, input, output, calls = 1, without = 0) =>
  ({ start, calls, callsWithTokens: calls - without, callsWithoutTokens: without, inputTokens: input, outputTokens: output, cacheReadTokens: 0 });

function report(overrides = {}) {
  return {
    generatedAt: '2026-01-07T12:00:00Z', window: '7d', anyRunning: false,
    totals: { calls: 3, callsWithTokens: 2, inputTokens: 400, outputTokens: 70, totalTokens: 470, cacheReadTokens: 60,
      cacheWriteTokens: 0, reasoningTokens: 0, cost: null, costCalls: 0, aiCredits: null, aiCreditsCalls: 0 },
    coverage: { callsWithoutTokens: 1, fromOlderVersions: 1, failedCallsWithoutTokens: 0, promptCharsWithoutTokens: 4000, responseCharsWithoutTokens: 800 },
    byRun: [{ runId: '7', kind: 'conversion', status: 'completed', startedAt: '2026-01-07T10:00:00Z', models: ['model-a'],
      calls: 3, callsWithTokens: 2, callsWithoutTokens: 1, inputTokens: 400, outputTokens: 70, totalTokens: 470, lastCallAt: '2026-01-07T11:00:00Z' }],
    byAgent: [
      { agent: '<img src=x onerror=alert(1)>', calls: 2, callsWithTokens: 2, inputTokens: 400, outputTokens: 70, totalTokens: 470,
        mean: 235, p50: 120, p95: 350, max: 350, models: ['model-<b>'] },
      { agent: 'AgentB', calls: 1, callsWithTokens: 0, inputTokens: 0, outputTokens: 0, totalTokens: 0, mean: null, p50: null, p95: null, max: null, models: [] },
    ],
    buckets: { hour: [bucket('2026-01-07T11:00:00Z', 400, 70, 3, 1)], day: [bucket('2026-01-07T00:00:00Z', 400, 70, 3, 1)], week: [] },
    firstCallAt: '2026-01-07T10:00:00Z', lastCallAt: '2026-01-07T11:00:00Z',
    ...overrides,
  };
}

function fixture(payloads) {
  const timers = [], urls = [];
  const root = { innerHTML: '' };
  const document = {
    hidden: false,
    addEventListener: () => {},
    getElementById: id => id === 'token-usage-container' ? { style: { display: '' } } : root,
  };
  const context = vm.createContext({
    document, window: {}, AbortController, URLSearchParams,
    setTimeout: (callback, delay) => { timers.push({ callback, delay }); return timers.length; },
    clearTimeout: () => {},
    fetch: url => {
      urls.push(url);
      const data = typeof payloads === 'function' ? payloads(url) : payloads;
      return Promise.resolve({ ok: true, json: async () => data });
    },
  });
  vm.runInContext(source, context);
  const view = new context.window.TokenUsageView('token-usage-root');
  return { view, root, timers, urls };
}

const target = (tku, value) => ({ closest: () => ({ dataset: { tku, value } }) });

test('names are escaped and calls without a count are shown apart, never as zero tokens', async () => {
  const f = fixture(report());
  await f.view.loadAndRender();

  assert.ok(!f.root.innerHTML.includes('<img src=x'));
  assert.ok(f.root.innerHTML.includes('&lt;img src=x onerror=alert(1)&gt;'));
  assert.ok(f.root.innerHTML.includes('model-&lt;b&gt;'));
  assert.match(f.root.innerHTML, /1 of 3 calls have no token count/);
  assert.match(f.root.innerHTML, /before this version/);
  assert.match(f.root.innerHTML, /characters, not tokens/);
  const agentB = f.root.innerHTML.slice(f.root.innerHTML.indexOf('<td>AgentB</td>'));
  assert.match(agentB.slice(0, agentB.indexOf('</tr>')), /<td class="num">—<\/td>/);
  assert.match(f.urls[0], /^\/api\/token-usage\?window=7d&tzOffsetMinutes=-?[0-9]+$/);
});

test('choosing a run filters by it and choosing it again shows all runs', async () => {
  const f = fixture(report());
  await f.view.loadAndRender();

  f.view.handle(target('run', '7'));
  await flush();
  assert.match(f.urls.at(-1), /runId=7/);
  assert.match(f.root.innerHTML, /Showing <strong>Run 7<\/strong>/);

  f.view.handle(target('run', '7'));
  await flush();
  assert.doesNotMatch(f.urls.at(-1), /runId=/);
});

test('it refreshes by itself only while a run is in progress', async () => {
  const quiet = fixture(report());
  await quiet.view.loadAndRender();
  assert.equal(quiet.timers.length, 0);

  const live = fixture(report({ anyRunning: true }));
  await live.view.loadAndRender();
  assert.equal(live.timers.length, 1);
  assert.match(live.root.innerHTML, /run in progress/);
});

test('the period toggle switches the chart without fetching again', async () => {
  const f = fixture(report());
  await f.view.loadAndRender();
  const fetched = f.urls.length;

  f.view.handle(target('period', 'hour'));

  assert.equal(f.urls.length, fetched);
  assert.match(f.root.innerHTML, /Tokens per hour/);
  assert.match(f.root.innerHTML, /<title>[^<]*Input: 400 tokens[^<]*Calls: 3 \(1 without a token count\)/);
});

test('runs and agents name the AI service; old records say not recorded; the parser / code / portal split is shown', async () => {
  const f = fixture(report({
    byRun: [
      { ...report().byRun[0], providers: ['GitHub Copilot'] },
      { runId: 'teach:t1', kind: 'teach', status: 'recorded', models: ['m-t'], providers: ['AzureOpenAI'], calls: 1, callsWithTokens: 1,
        callsWithoutTokens: 0, inputTokens: 10, outputTokens: 5, totalTokens: 15, lastCallAt: '2026-01-07T10:30:00Z' },
      { runId: 'chat', kind: 'chat', status: 'recorded', models: ['m-c'], providers: ['openai'], calls: 1, callsWithTokens: 1,
        callsWithoutTokens: 0, inputTokens: 1, outputTokens: 1, totalTokens: 2, lastCallAt: '2026-01-07T10:20:00Z' },
    ],
    byArea: [
      { area: 'parser', calls: 1, callsWithTokens: 1, totalTokens: 15000 },
      { area: 'code', calls: 3, callsWithTokens: 2, totalTokens: 470 },
      { area: 'portal', calls: 0, callsWithTokens: 0, totalTokens: 0 },
    ],
  }));
  await f.view.loadAndRender();
  const html = f.root.innerHTML;
  assert.match(html, /GitHub Copilot · model-a/);
  assert.match(html, /Azure OpenAI · m-t/);
  assert.match(html, /openai · m-c/, 'the client library name is shown as it is, not guessed');
  assert.match(html, /not recorded · model-&lt;b&gt;/, 'agents from older records have no service');
  assert.match(html, /<strong>Parser<\/strong>\s*1 calls · 15.0k tokens/);
  assert.match(html, /<strong>Code<\/strong>\s*3 calls · 470 tokens/);
  assert.match(html, /<strong>Portal<\/strong>\s*0 calls · no token count/);
  assert.equal(f.view.serviceLabel('OpenAI'), 'OpenAI');
  assert.equal(f.view.serviceLabel(''), 'not recorded');
});

test('with nothing recorded it says so plainly', async () => {
  const empty = report({
    totals: { calls: 0, callsWithTokens: 0, inputTokens: 0, outputTokens: 0, totalTokens: 0, cacheReadTokens: 0, cost: null, aiCredits: null },
    coverage: { callsWithoutTokens: 0, fromOlderVersions: 0, failedCallsWithoutTokens: 0, promptCharsWithoutTokens: 0, responseCharsWithoutTokens: 0 },
    byRun: [], byAgent: [], buckets: { hour: [], day: [], week: [] }, firstCallAt: null, lastCallAt: null,
  });
  const f = fixture(empty);
  await f.view.loadAndRender();
  assert.match(f.root.innerHTML, /No AI calls recorded yet/);
  assert.doesNotMatch(f.root.innerHTML, /tku-banner/);
});
