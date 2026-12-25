#!/usr/bin/env node
// Ultimate Morpion sentinel: plays with finger taps on the live site (what the iPhone app loads), every hour from the
// PC's crontab. Adapted from Makhos' (thai-chess/scripts/sentinelle).
//
//   node scripts/sentinelle/sentinelle.mjs           every check, one line each, exit 0 when all passed
//   ... --json                                       the same, as JSON
//   ... --alert                                      Telegram alert after two failed runs in a row (crontab)
//   ... --base http://localhost:8000                 another server (lamdera live)
//
// Checks: the home screen gets its profile from the backend; an online game is found, a move goes through the
// server and the opponent answers, then leaving aborts it (before the 4th move: no rating change, see
// Ladder.abortBefore); a game against the bot on the device; the leaderboard; the notification relay.
// Each run is appended to ~/.local/state/morpion-sentinelle.jsonl. Two failed runs in a row send one Telegram
// message in the morpion thread, then nothing more until a run passes again.
// With --alert it also takes the players' reports kept by the relay (POST /reports/take, the shared secret from the
// PC's keychain), appends them to ~/.local/state/morpion-reports.jsonl and tells them on Telegram (morpion thread).

import { execFileSync } from 'node:child_process';
import { appendFileSync, existsSync, mkdirSync, readFileSync } from 'node:fs';
import { homedir } from 'node:os';
import { join } from 'node:path';
import { chromium, devices } from 'playwright';

const args = process.argv.slice(2);
const SITE = args.includes('--base') ? args[args.indexOf('--base') + 1] : 'https://morpion.lamdera.app';
const RELAY = 'https://morpion-push.charlontank.workers.dev/';
const STATE_DIR = join(homedir(), '.local', 'state');
const LOG = join(STATE_DIR, 'morpion-sentinelle.jsonl');
const sleep = (ms) => new Promise((r) => setTimeout(r, ms));
const results = [];
const record = (name, ok, detail) => {
  results.push({ name, ok, detail });
  if (!args.includes('--json')) console.log(`${ok ? 'ok  ' : 'FAIL'} ${name}: ${detail}`);
};

async function waitFor(fn, ms = 15000, step = 250) {
  const end = Date.now() + ms;
  while (Date.now() < end) {
    const v = await fn().catch(() => null);
    if (v) return v;
    await sleep(step);
  }
  return null;
}

const playable = (p) => p.locator('[role="button"][aria-label^="cell "]');
const filled = (p) => p.$$eval('[id^="cell_"]', (cells) => cells.filter((c) => c.querySelector('svg')).length);

async function homeReady(p) {
  await p.goto(SITE + '/', { waitUntil: 'load', timeout: 30000 });
  const chip = await waitFor(async () => {
    const t = (await p.locator('#profile-chip').innerText()).replace(/\s+/g, ' ').trim();
    return /\d{3,4}\??$/.test(t) ? t : null;
  }, 20000);
  if (!chip) throw new Error('no profile chip: the backend never answered');
  return chip;
}

const CHECKS = {
  async home(p) {
    return 'profile ' + (await homeReady(p));
  },

  async online(p) {
    await homeReady(p);
    await p.locator('#start-online-game-button').tap();
    const opponent = await waitFor(async () => (await p.locator('#online-opponent').innerText()).trim(), 30000);
    if (!opponent) throw new Error('no game within 30 s');
    if (!(await waitFor(async () => (await playable(p).count()) > 0, 40000))) throw new Error(`never our turn against ${opponent}`);
    const before = await filled(p);
    await playable(p).first().tap();
    if (!(await waitFor(async () => (await filled(p)) > before, 5000))) throw new Error('our move was not shown');
    const answered = await waitFor(async () => (await filled(p)) > before + 1 && (await playable(p).count()) > 0, 40000);
    if (!answered) throw new Error(`${opponent} never answered`);
    await p.locator('#forfeit-button').tap();
    await p.locator('#forfeit-confirm').tap();
    const result = await waitFor(async () => (await p.locator('#online-result').innerText()).replace(/\s+/g, ' ').trim(), 10000);
    if (!result) throw new Error('no result after leaving the game');
    if (!/annulée|aborted/i.test(result)) throw new Error('leaving early did not abort the game: ' + result.slice(0, 80));
    return `against ${opponent}, a move each way, then aborted`;
  },

  async bot(p) {
    await homeReady(p);
    await p.locator('#gameWithBot').tap();
    await p.locator('#difficulty-easy').tap();
    await p.locator('#human-starts-button').tap();
    if (!(await waitFor(async () => (await playable(p).count()) > 0, 10000))) throw new Error('no board');
    await playable(p).first().tap();
    const answered = await waitFor(async () => (await filled(p)) >= 2 && (await playable(p).count()) > 0, 15000);
    if (!answered) throw new Error('the bot never answered');
    return 'a move each way';
  },

  // Two people on one phone (O could never play until 25/12/2026), and no zoom on a double tap
  async friend(p) {
    await homeReady(p);
    const touch = await p.evaluate(() => getComputedStyle(document.querySelector('#gameWithFriend')).touchAction);
    if (touch !== 'manipulation') throw new Error('a double tap zooms: touch-action is ' + touch);
    await p.locator('#gameWithFriend').tap();
    for (let move = 1; move <= 4; move++) {
      if (!(await waitFor(async () => (await playable(p).count()) > 0, 5000))) throw new Error(`nobody can play move ${move}`);
      await playable(p).first().tap();
      if (!(await waitFor(async () => (await filled(p)) >= move, 5000))) throw new Error(`move ${move} was not shown`);
    }
    return 'two moves each on one phone';
  },

  async leaderboard(p) {
    await p.goto(SITE + '/leaderboard', { waitUntil: 'load', timeout: 30000 });
    const rows = await waitFor(async () => {
      const n = await p.locator('#leaderboard-table tr, #leaderboard-table > div').count();
      return n >= 10 ? n : null;
    }, 20000);
    if (!rows) throw new Error('fewer than 10 rows');
    return `${rows} rows`;
  },
};

async function relay() {
  try {
    const r = await fetch(RELAY);
    const j = await r.json();
    const set = (b) => (b ? 'set' : 'MISSING');
    record('relay', j.ok && j.apns && j.fcm && j.secret, `apns key ${set(j.apns)}, fcm key ${set(j.fcm)}, secret ${set(j.secret)}`);
  } catch (e) {
    record('relay', false, 'unreachable: ' + e.message);
  }
}

async function main() {
  await relay();
  // Playwright 1.57 with the PC's headless Chrome (other setups hang on screenshots), or Playwright's own
  const pcChrome = join(homedir(), '.cache/ms-playwright/chromium_headless_shell-1255/chrome-headless-shell-linux64/chrome-headless-shell');
  const executablePath = process.env.CHROME_PATH || (existsSync(pcChrome) ? pcChrome : undefined);
  const browser = await chromium.launch(executablePath ? { executablePath } : {});
  for (const [name, check] of Object.entries(CHECKS)) {
    const ctx = await browser.newContext({ ...devices['iPhone 13'], locale: 'fr-FR' });
    const p = await ctx.newPage();
    const errors = [];
    p.on('pageerror', (e) => errors.push(e.message));
    try {
      const detail = await check(p);
      record(name, errors.length === 0, errors.length ? 'page error: ' + errors[0] : detail);
    } catch (e) {
      record(name, false, e.message.split('\n')[0]);
    } finally {
      await ctx.close().catch(() => {});
    }
  }
  await browser.close();

  const run = { at: new Date().toISOString(), ok: results.every((r) => r.ok), results };
  mkdirSync(STATE_DIR, { recursive: true });
  appendFileSync(LOG, JSON.stringify(run) + '\n');
  if (args.includes('--json')) console.log(JSON.stringify(run));
  if (args.includes('--alert')) {
    alert();
    await relayReports();
  }
  process.exit(run.ok ? 0 : 1);
}

const REASONS = { 'offensive name': 'pseudo offensant', cheating: 'triche', other: 'autre' };

async function relayReports() {
  try {
    const secret = execFileSync('security', ['find-generic-password', '-a', 'morpion', '-s', 'morpion-push-secret', '-w'], { encoding: 'utf8' }).trim();
    const r = await fetch(RELAY + 'reports/take', { method: 'POST', headers: { authorization: `Bearer ${secret}` } });
    const { reports = [] } = await r.json();
    if (!reports.length) return;
    for (const report of reports) appendFileSync(join(STATE_DIR, 'morpion-reports.jsonl'), JSON.stringify(report) + '\n');
    const lines = reports.map((x) => `• « ${x.name} »${x.target === 'bot' ? ' (bot)' : ''} pour ${REASONS[x.reason] ?? x.reason}, signalé par ${x.from}`);
    const text = (reports.length === 1 ? 'Un signalement dans Morpion' : `${reports.length} signalements dans Morpion`) + '\n' + lines.join('\n');
    execFileSync('asp', ['telegram', 'send', '--session', 'morpion', '--text', text], { stdio: 'inherit' });
  } catch (e) {
    console.error('sentinelle: reports not relayed: ' + e.message);
  }
}

// One Telegram message when two runs in a row failed, not again until a run passes.
function alert() {
  const runs = readFileSync(LOG, 'utf8').trim().split('\n').slice(-3).map((l) => JSON.parse(l));
  const [before, prev, last] = [runs.at(-3), runs.at(-2), runs.at(-1)];
  if (!last || last.ok || !prev || prev.ok || (before && !before.ok)) return;
  const failed = last.results.filter((r) => !r.ok).map((r) => `${r.name} (${r.detail})`).join(' ; ');
  try {
    execFileSync('asp', ['telegram', 'send', '--session', 'morpion', '--text', `Sentinelle morpion : ça ne marche plus depuis 2 passages. ${failed}`], { stdio: 'inherit' });
  } catch {
    console.error('sentinelle: the Telegram alert could not be sent');
  }
}

main().catch((e) => {
  console.error(e);
  process.exit(2);
});
