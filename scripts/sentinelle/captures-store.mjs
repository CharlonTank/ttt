// Store screenshots of the live game, for the App Store (iPhone 6.9", 1320 x 2868) and Google Play (1080 x 2400),
// in French and English. Plays nothing ranked: a game against the computer, the tutorial, the challenge link
// and the leaderboard.
//
//   cd scripts/sentinelle && ~/.local/bin/node captures-store.mjs ../../capacitor/store/screens
import { chromium } from 'playwright';
import { existsSync, mkdirSync } from 'fs';
import { homedir } from 'os';
import { join } from 'path';

const OUT = process.argv[2] || 'screens';
const SITE = 'https://morpion.lamdera.app';
const DEVICES = {
  iphone: { viewport: { width: 440, height: 956 }, deviceScaleFactor: 3, isMobile: true, hasTouch: true },
  android: { viewport: { width: 360, height: 800 }, deviceScaleFactor: 3, isMobile: true, hasTouch: true },
};
const pcChrome = join(homedir(), '.cache/ms-playwright/chromium_headless_shell-1255/chrome-headless-shell-linux64/chrome-headless-shell');
const browser = await chromium.launch(existsSync(pcChrome) ? { executablePath: pcChrome } : {});
const sleep = (ms) => new Promise((r) => setTimeout(r, ms));
const playable = (p) => p.locator('[role="button"][aria-label^="cell "]');

async function home(p, lang) {
  await p.goto(SITE + '/', { waitUntil: 'load' });
  await p.waitForFunction(() => /\d{3,4}\??$/.test(document.querySelector('#profile-chip')?.innerText.trim() || ''), null, { timeout: 20000 });
  await p.getByRole('button', { name: lang.toUpperCase(), exact: true }).first().tap().catch(() => {});
  await sleep(1500);
}

try {
  for (const [device, opts] of Object.entries(DEVICES)) {
    for (const lang of ['fr', 'en']) {
      const dir = join(OUT, device, lang);
      mkdirSync(dir, { recursive: true });
      const ctx = await browser.newContext({ ...opts, locale: lang === 'fr' ? 'fr-FR' : 'en-US' });
      const p = await ctx.newPage();
      const shot = async (name) => {
        await sleep(900);
        await p.screenshot({ path: join(dir, `${name}.png`) });
      };

      await home(p, lang);
      await shot('1-home');

      // a game against the computer, a few moves in
      await p.locator('#gameWithBot').tap();
      await p.locator('#difficulty-hard').tap();
      await p.locator('#human-starts-button').tap();
      for (let i = 0; i < 7; i++) {
        await p.waitForFunction(() => document.querySelectorAll('[role="button"][aria-label^="cell "]').length > 0, null, { timeout: 15000 });
        const cells = playable(p);
        const n = await cells.count();
        await cells.nth((i * 5 + 3) % n).tap();
        await sleep(1200);
      }
      await shot('2-game');

      // the challenge link
      await home(p, lang);
      await p.locator('#challenge-friend').tap();
      await p.waitForFunction(() => /\/d\/[A-Z0-9]{6}/.test(document.querySelector('#challenge-link')?.textContent || ''), null, { timeout: 15000 });
      await shot('3-challenge');
      await p.locator('#challenge-cancel').tap();

      // the leaderboard
      await p.locator('#leaderboard').tap();
      await p.waitForFunction(() => document.querySelectorAll('#leaderboard-table tr').length >= 10, null, { timeout: 20000 });
      await shot('4-leaderboard');

      // the tutorial
      await home(p, lang);
      await p.locator('#toggleRules').tap();
      await shot('5-rules');
      await ctx.close();
      console.log('ok', device, lang);
    }
  }
} finally {
  await browser.close();
}
