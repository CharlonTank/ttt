#!/usr/bin/env node
// The copy of the game inside the iPhone app (capacitor/www/game.html, made by capacitor/embed.mjs), opened as the
// app opens it: under the site's address, with nothing else reachable. A game against a bot is played, then the
// network comes back and the server must answer without the page being opened again.
//
//   node capacitor/embed.mjs && node scripts/sentinelle/embarque.mjs [--old] [--shots DIR]
//
// --old: as if the site had moved on since the app was built. The game goes on when the network is back, and the
// site's own page opens once the player is on the home screen again.
//
// In Chrome; in Safari's engine, the iPhone's, with SAFARI=an executable and PLAYWRIGHT=the folder of the Playwright it
// goes with (on the PC: ~/.local/share/morpion-deploy/safari/copie.sh runs both browsers, both cases).
import { existsSync, readFileSync } from 'node:fs';
import { homedir } from 'node:os';
import { dirname, join } from 'node:path';
import { fileURLToPath } from 'node:url';
import { createRequire } from 'node:module';

const args = process.argv.slice(2);
const SHOTS = args.includes('--shots') ? args[args.indexOf('--shots') + 1] : '';
const SITE = 'https://morpion.lamdera.app/';
const OLD = args.includes('--old');
const file = readFileSync(join(dirname(fileURLToPath(import.meta.url)), '../../capacitor/www/game.html'), 'utf8');
const html = OLD ? file.replace(/(window\.morpionCopy = )"\w+"/, '$1"OLDCOPY"') : file;

// The PC's headless Chrome, as in sentinelle.mjs
const pcChrome = join(homedir(), '.cache/ms-playwright/chromium_headless_shell-1255/chrome-headless-shell-linux64/chrome-headless-shell');
const executablePath = process.env.CHROME_PATH || (existsSync(pcChrome) ? pcChrome : undefined);
const { chromium, webkit } = createRequire(process.env.PLAYWRIGHT || import.meta.url)(process.env.PLAYWRIGHT ? 'playwright-core' : 'playwright');
const SAFARI = process.env.SAFARI;
const browser = SAFARI
  ? await webkit.launch({ executablePath: SAFARI })
  : await chromium.launch({ args: ['--mute-audio'], ...(executablePath ? { executablePath } : {}) });
const context = await browser.newContext({ viewport: { width: 402, height: 874 }, locale: 'en-US', hasTouch: true, serviceWorkers: 'block' });
const page = await context.newPage();
if (process.env.TALK) page.on('console', (m) => console.log('  >', ((Date.now() - began) / 1000).toFixed(1), m.text().slice(0, 160)));
const began = Date.now();
let cut = true;
const asked = [], errors = [];
page.on('pageerror', (e) => errors.push(String(e)));
let served = false, opened = 0;
await page.route('**/*', (route) => {
  const url = route.request().url();
  if (!served && url === SITE) return (served = true), route.fulfill({ contentType: 'text/html; charset=utf-8', body: html });
  if (!cut && url === SITE && route.request().isNavigationRequest()) {
    opened++; // a slow network: the copy must wait for the site's page, not ask for it again
    return void setTimeout(() => route.continue().catch(() => {}), 7000);
  }
  if (!cut) return route.continue();
  if (!/^(data|blob):/.test(url)) asked.push(url);
  if (url === SITE && asked.length % 2) return; // one question in two never gets an answer: the next ones must still leave
  return route.abort('internetdisconnected');
});
let heard = 0;
await page.routeWebSocket(/\/_w/, (ws) => {
  if (cut) return void ws.close();
  const server = ws.connectToServer();
  ws.onMessage((m) => server.send(m));
  server.onMessage((m) => (heard++, ws.send(m)));
});
const shot = async (name) => SHOTS && (await page.screenshot({ path: join(SHOTS, `copy-${SAFARI ? 'safari-' : ''}${name}.png`) }));
const until = async (what, fn, ms) => {
  for (const end = Date.now() + ms; Date.now() < end; await page.waitForTimeout(200)) {
    const v = await fn().catch(() => null);
    if (v) return v;
  }
  await shot('failed');
  throw new Error(what);
};
const cells = page.locator('[role="button"][aria-label^="cell "]');
const playable = () => cells.evaluateAll((all) => all.map((c) => c.getAttribute('aria-label')).join());
try {
  await page.goto(SITE);
  await until('no home screen without internet', () => page.locator('#gameWithBot').isVisible(), 10000);
  await shot('1-home');
  await page.locator('#gameWithBot').tap();
  await page.waitForTimeout(500);
  await shot('2-bot-menu');
  await page.getByRole('button', { name: /easy|facile/i }).first().tap();
  await page.waitForTimeout(500);
  if (!(await cells.count())) await page.getByRole('button', { name: /^(\W*)(me|you|i start|you start|moi|toi|x)\b/i }).first().tap();
  for (let move = 1; move <= 5; move++) {
    await until(`move ${move}: never our turn against the bot`, async () => (await cells.count()) > 0, 20000);
    const before = await playable();
    await cells.first().tap();
    await until(`move ${move}: not taken`, async () => (await playable()) !== before, 8000);
    await page.waitForTimeout(400);
  }
  await shot('3-game');
  // The site's page is asked for on purpose: is it back, and still this version?
  const missing = asked.filter((url) => !/^\/($|sw\.js|favicon\.ico|_)/.test(new URL(url).pathname));
  if (missing.length) throw new Error(`asked for files the copy does not carry: ${missing.join(' ')}`);
  const [copy, address] = await page.evaluate(() => ((window.samePage = true), [window.morpionCopy, location.href]));
  cut = false;
  if (OLD) await page.waitForTimeout(8000);
  else await until('the network is back, the server never spoke', async () => heard > 0, 40000);
  await page.waitForTimeout(3000);
  if (OLD && heard) throw new Error('an old copy talked to the server');
  if (!(await page.evaluate(() => window.samePage)) || !(await until('the game is gone', () => cells.count(), 10000))) throw new Error('the page was opened again: the game against the bot is lost');
  await shot('4-network-back');
  if (OLD) {
    await page.getByRole('button', { name: /^forfeit$/i }).tap();
    await page.getByRole('button', { name: /^confirm forfeit$/i }).tap();
    await page.waitForTimeout(800);
    await shot('5-forfeited');
    await page.getByRole('button', { name: /^back to menu$/i }).last().tap();
    await page.getByRole('button', { name: /^back$/i }).tap(); // the choice of the bot's level, then home
    await until("on the home screen, the site's own page never opened", () => page.evaluate(() => !window.samePage && !window.morpionCopy && !!document.getElementById('gameWithBot')), 20000);
    await until("the site's own page never heard the server", async () => heard > 0, 20000);
    if (opened !== 1) throw new Error(`the site's page was asked for ${opened} times`);
  }
  console.log(`[copy${SAFARI ? ' in Safari' : ''}${OLD ? ', older than the site' : ''}] OK: 5 moves against the bot without internet, then the server is back and the game goes on; copy ${copy} at ${address}; page errors: ${errors.join(' | ') || 'none'}`);
} catch (e) {
  console.log(`[copy${SAFARI ? ' in Safari' : ''}${OLD ? ', older than the site' : ''}] FAILED: ${e.message}; page errors: ${errors.join(' | ') || 'none'}; asked: ${[...new Set(asked)].join(' ')}`);
  process.exitCode = 1;
} finally {
  await browser.close();
}
