// Every button of every page, in French and English, on five phone widths: its words stay inside it (3 px at least).
//   node scripts/sentinelle/boutons.mjs [URL] [fr-FR|en-US]     signs nobody up and plays no ranked game
import { createRequire } from 'module';
const require = createRequire(import.meta.url);
const { chromium, devices } = require('playwright');
const out = (process.env.SHOTS || '/tmp') + '/', url = process.argv[2] || 'https://morpion.lamdera.app/';
const exe = process.env.HOME + '/.cache/ms-playwright/chromium_headless_shell-1255/chrome-headless-shell-linux64/chrome-headless-shell';
const browser = await chromium.launch({ executablePath: exe, args: ['--mute-audio'] });
if (url.includes('localhost')) { const k = await (await browser.newContext()).newPage(); await k.goto(url); await k.waitForTimeout(3000); }
let bad = 0, seen = 0; const found = new Map();
const measure = (p) => p.evaluate(() => { const r = []; for (const b of document.querySelectorAll('button, [role="button"]')) { if (!b.innerText?.trim() || !b.offsetParent && getComputedStyle(b).position !== 'fixed') continue; const box = b.getBoundingClientRect(); const g = document.createRange(); g.selectNodeContents(b); const t = g.getBoundingClientRect(); const room = Math.min(t.left - box.left, box.right - t.right); const st = getComputedStyle(b), drawn = st.backgroundColor !== 'rgba(0, 0, 0, 0)' || parseFloat(st.borderLeftWidth) > 0, cut = [b, ...b.querySelectorAll('*')].some((e) => getComputedStyle(e).textOverflow === 'ellipsis'); r.push({ need: cut ? -1e9 : drawn ? 3 : -0.5, id: b.id, text: b.innerText.trim().replace(/\s+/g, ' ').slice(0, 40), room: Math.round(room * 10) / 10, out: box.left < -0.5 || box.right > innerWidth + 0.5 }); } return { r, wide: document.documentElement.scrollWidth > innerWidth }; });
const run = async (width, locale) => {
  const c = await browser.newContext({ ...devices['iPhone 13'], viewport: { width, height: 760 }, locale, timezoneId: 'Asia/Bangkok' }); const p = await c.newPage(); p.setDefaultTimeout(20000);
  const look = async (name) => { await p.waitForTimeout(350); const { r, wide } = await measure(p); seen += r.length; for (const b of r) if (b.room < b.need || b.out) { bad++; const k = `${locale} ${b.id.replace(/\d+/g, 'N')}${b.id ? '' : b.text}`; const w = found.get(k) || { pages: new Set(), widths: new Set(), text: b.text, room: b.room, out: b.out }; w.pages.add(name); w.widths.add(width); w.room = Math.min(w.room, b.room); w.out ||= b.out; found.set(k, w); } if (wide) { bad++; const k = locale + ' page wider than the screen'; const w = found.get(k) || { pages: new Set(), widths: new Set(), text: '', room: 0 }; w.pages.add(name); w.widths.add(width); found.set(k, w); } };
  try {
    await p.goto(url); await p.locator('#leaderboard').waitFor(); await p.waitForTimeout(2600); await look('home'); await p.screenshot({ path: out + `b-${width}-${locale}.png` });
    // the longest it gets: a two-digit count of friends online
    await p.evaluate(() => { const b = document.getElementById('friends'); b.firstChild.textContent = b.innerText.replace(/ \(.*/, '') + ' (12)'; }); await look('home, 12 friends online');
    for (const path of ['leaderboard', 'account', 'tournament', 'games', 'friends']) { await p.goto(url + path); await p.waitForTimeout(1500); await look(path); }
    await p.locator('#friend-search').fill('ma'); await p.locator('#friend-players-found-0').waitFor(); await look('friends found'); await p.locator('#friend-players-found-0').click(); await p.locator('#player-figures').waitFor(); await look('card');
    await p.locator('#report-button').click(); await look('report'); await p.goto(url); await p.locator('#toggleRules').click(); await look('rules');
    await p.goto(url); await p.locator('#gameWithBot').click(); await look('bot: level'); await p.locator('#difficulty-easy').click(); await look('bot: who starts');
    await p.goto(url); await p.locator('#gameWithFriend').click(); await look('two on a phone');
  } catch (e) { bad++; console.log('BAD ', width, locale, e.message.split('\n').slice(0, 3).join(' ')); }
  await c.close();
};
for (const locale of (process.argv[3] || 'fr-FR,en-US').split(',')) await Promise.all([320, 360, 375, 402, 430].map((w) => run(w, locale)));
for (const [k, w] of found) console.log('BAD ', k, '|', w.text, '| room', w.room, w.out ? 'OUT OF THE SCREEN' : '', '|', [...w.widths].join(' '), '|', [...w.pages].join(', '));
console.log(seen, 'buttons measured,', bad ? bad + ' BAD' : 'ALL OK'); await browser.close(); process.exit(bad ? 1 : 0);
