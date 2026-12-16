#!/usr/bin/env node
// The network goes away during an online game, on our turn, and comes back once the turn has run out (Raphael's
// game of 16/12): the screen must say it is reconnecting, then show how the game ended. A guest loses one game.
//
//   node scripts/sentinelle/coupure.mjs [--base URL] [--shots DIR]

import { existsSync } from 'node:fs';
import { homedir } from 'node:os';
import { join } from 'node:path';
import { chromium, devices } from 'playwright';

const args = process.argv.slice(2);
const option = (name, value) => (args.includes(name) ? args[args.indexOf(name) + 1] : value);
const SITE = option('--base', 'https://morpion.lamdera.app');
const SHOTS = option('--shots', '');
const sleep = (ms) => new Promise((r) => setTimeout(r, ms));

// The PC's headless Chrome, as in sentinelle.mjs
const pcChrome = join(homedir(), '.cache/ms-playwright/chromium_headless_shell-1255/chrome-headless-shell-linux64/chrome-headless-shell');
const executablePath = process.env.CHROME_PATH || (existsSync(pcChrome) ? pcChrome : undefined);
const browser = await chromium.launch(executablePath ? { executablePath } : {});
const context = await browser.newContext({ ...devices['Galaxy S9+'], locale: 'fr-FR' });
const page = await context.newPage();
let cut = false;
const open = new Set();
await page.routeWebSocket(/\/_w$/, (ws) => {
  if (cut) return void ws.close();
  const server = ws.connectToServer();
  const pair = { ws, server };
  open.add(pair);
  ws.onMessage((m) => cut || server.send(m));
  server.onMessage((m) => cut || ws.send(m));
  ws.onClose(() => (open.delete(pair), server.close()));
  server.onClose(() => (open.delete(pair), ws.close()));
});
const shot = async (name) => SHOTS && (await page.screenshot({ path: join(SHOTS, name + '.png') }));
const until = async (what, fn, ms) => {
  const end = Date.now() + ms;
  while (Date.now() < end) {
    const v = await fn().catch(() => null);
    if (v) return v;
    await sleep(250);
  }
  await shot('failed');
  throw new Error(what);
};

try {
  await page.goto(SITE + '/');
  await page.locator('#start-online-game-button').tap();
  await until('never our turn', async () => (await page.locator('[role="button"][aria-label^="cell "]').count()) > 0, 60000);
  await shot('1-our-turn');
  cut = true;
  for (const { ws, server } of [...open]) {
    await server.close();
    await ws.close();
  }
  open.clear();
  await until('no word of the reconnection past the deadline', async () => /reconnexion|reconnecting/i.test(await page.locator('body').innerText()), 45000);
  await shot('2-cut-off');
  if (await page.locator('#online-result').count()) throw new Error('the game ended on screen while cut off');
  await sleep(3000);
  cut = false;
  const result = await until('the reconnection does not show the ending', async () => (await page.locator('#online-result').innerText()).replace(/\s+/g, ' ').trim(), 15000);
  await shot('3-back');
  console.log('ok   cut off then back: ' + result.slice(0, 120));
} catch (e) {
  console.log('FAIL ' + e.message);
  process.exitCode = 1;
} finally {
  await browser.close();
}
