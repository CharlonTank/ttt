#!/usr/bin/env node
// The friend's side of a challenge, for the Android test (capacitor/tests/android/smoke.py): a new guest opens the
// challenge link in a headless browser and says what happened, then stays on the page so the challenge stays theirs.
//
//   node scripts/sentinelle/accept-challenge.mjs CODE [SECONDS]
//
// Prints one line, as soon as it is known:
//   "waiting"  the challenger is away: the backend told them by notification (Ladder.acceptChallenge)
//   "started"  the challenger was still connected: the game started at once
//   "expired" / "busy" / "nothing"
import { existsSync } from 'node:fs';
import { homedir } from 'node:os';
import { join } from 'node:path';
import { chromium } from 'playwright';

const [code, seconds = '90'] = process.argv.slice(2);
const SITE = 'https://morpion.lamdera.app';
const sleep = (ms) => new Promise((r) => setTimeout(r, ms));

const pcChrome = join(homedir(), '.cache/ms-playwright/chromium_headless_shell-1255/chrome-headless-shell-linux64/chrome-headless-shell');
const executablePath = process.env.CHROME_PATH || (existsSync(pcChrome) ? pcChrome : undefined);
const browser = await chromium.launch(executablePath ? { executablePath } : {});
const page = await (await browser.newContext({ locale: 'en-US' })).newPage();
await page.goto(`${SITE}/d/${code}`, { waitUntil: 'load', timeout: 30000 });

let outcome = 'nothing';
const end = Date.now() + 30000;
while (Date.now() < end) {
  const body = await page.innerText('body').catch(() => '');
  if ((await page.locator('[id^="cell_"]').count().catch(() => 0)) > 0) outcome = 'started';
  else if (/as soon as they're back/.test(body)) outcome = 'waiting';
  else if (/no longer valid/.test(body)) outcome = 'expired';
  else if (/in a game right now/.test(body)) outcome = 'busy';
  if (outcome !== 'nothing') break;
  await sleep(500);
}
console.log(outcome);
await sleep(Number(seconds) * 1000);
await browser.close();
