#!/usr/bin/env node
// The copy of the game inside the iPhone app: www/game.html, one page with its script, fonts and sounds.
//
//   node capacitor/embed.mjs [URL]        default: https://morpion.lamdera.app
//
// Charles, 26/12/2026, version 1.2 just installed and opened in airplane mode: « No connection », then « la PREMIÈRE
// FOIS il faut que je lance l'app avec internet ». The site's service worker (public/sw.js) keeps the game only once
// the app has been opened with a network. The app shows this copy when the site can't be reached and nothing was kept
// (AppDelegate.swift, OfflineGamePlugin), under the site's own address: same settings, same player, and the server is
// back as soon as the network is.
//
// Made from the live site before every build (ios-testflight.yml, tests/iphone/run.sh); not kept in git.
import { mkdirSync, writeFileSync } from 'node:fs';
import { dirname, join } from 'node:path';
import { fileURLToPath } from 'node:url';

const site = (process.argv[2] || 'https://morpion.lamdera.app').replace(/\/$/, '');
const out = join(dirname(fileURLToPath(import.meta.url)), 'www', 'game.html');

async function get(path) {
  for (let attempt = 1; ; attempt++) {
    try {
      const response = await fetch(site + path, { signal: AbortSignal.timeout(30000) });
      if (!response.ok) throw new Error(`HTTP ${response.status}`);
      return Buffer.from(await response.arrayBuffer());
    } catch (e) {
      if (attempt === 4) throw new Error(`${path}: ${e.message}`);
      await new Promise((r) => setTimeout(r, attempt * 3000));
    }
  }
}
const once = (text, part, what) => {
  if (text.split(part).length !== 2) throw new Error(`${what}: expected exactly once in the page`);
};

let html = (await get('/')).toString('utf8');
const tag = /<script src="(\/frontend\.[A-Za-z0-9]+\.js)" type="module"><\/script>/.exec(html);
if (!tag) throw new Error('the page has no /frontend.….js script: did Lamdera change its page?');
let script = (await get(tag[1])).toString('utf8');

const files = (pattern) => [...new Set(script.match(pattern) || [])];
const fonts = files(/\/fonts\/[\w.-]+\.woff2/g);
const sounds = files(/\/sounds\/[\w.-]+\.(?:wav|mp3)/g);
if (!fonts.length || !sounds.length) throw new Error('no font or no sound in the script: this file must be adapted');
const other = files(/["'(]\/[\w./-]+\.(?:png|svg|webp|jpg|css|json|js)\b/g);
if (other.length) throw new Error(`the script asks for files this copy does not carry: ${other.join(' ')}`);

const data = Object.fromEntries(
  await Promise.all([...fonts, ...sounds].map(async (path) => [path, (await get(path)).toString('base64')])),
);
for (const font of fonts) script = script.replaceAll(font, `data:font/woff2;base64,${data[font]}`);

// elm-pkg-js/audio.js fetches the sounds: they come from the page itself
const soundsHere = `(function () {
  var kept = ${JSON.stringify(Object.fromEntries(sounds.map((path) => [path, data[path]])))};
  var ask = window.fetch;
  window.fetch = function (what, how) {
    var sound = typeof what === 'string' && kept[what];
    if (!sound) return ask.apply(this, arguments);
    var bytes = Uint8Array.from(atob(sound), function (c) { return c.charCodeAt(0); });
    return Promise.resolve(new Response(bytes, { headers: { 'Content-Type': /mp3$/.test(what) ? 'audio/mpeg' : 'audio/wav' } }));
  };
})();`;

// The app may be months older than the site, and an old page must not talk to a newer server. The copy connects only if
// the site still serves this very script; otherwise it stays offline while a game is on, and leaves for the site as
// soon as the home screen shows.
const versionHere = `(function () {
  var Socket = window.WebSocket, ask = window.fetch, same = false, looking = false, leaving = 0;
  function look() {
    // On its way to the site's page, however slow: asking for it again would interrupt it
    if (same || looking || Date.now() - leaving < 20000) return;
    looking = true;
    // A question left without an answer must not hold back the next ones
    var stop = new AbortController(), late = setTimeout(function () { stop.abort(); }, 8000);
    ask.call(window, '/', { cache: 'no-store', signal: stop.signal }).then(function (r) { return r.text(); }).then(function (page) {
      var live = (/\\/frontend\\.([A-Za-z0-9]+)\\.js/.exec(page) || [])[1];
      if (live) console.log('[copy] the site answers with ' + live + ', this copy is ' + window.morpionCopy);
      if (live === window.morpionCopy) same = true;
      else if (live && document.getElementById('gameWithBot')) { leaving = Date.now(); location.replace('/'); }
    }).catch(function (e) { console.log('[copy] no site yet: ' + e); }).then(function () { clearTimeout(late); looking = false; });
  }
  // Until then, a connection that closes at once without leaving the page (Safari throws on a made-up address)
  function closed(url) {
    var socket = new EventTarget();
    Object.assign(socket, { url: url, readyState: 0, binaryType: 'blob', bufferedAmount: 0, send: function () {}, close: function () {} });
    setTimeout(function () {
      socket.readyState = 3;
      ['error', 'close'].forEach(function (what) {
        var event = what === 'close' ? new CloseEvent('close', { code: 1006, wasClean: false }) : new Event('error');
        if (typeof socket['on' + what] === 'function') socket['on' + what](event);
        socket.dispatchEvent(event);
      });
    }, 20);
    return socket;
  }
  function Gate(url, protocols) {
    if (!same) { look(); return closed(url); }
    return protocols === undefined ? new Socket(url) : new Socket(url, protocols);
  }
  Gate.prototype = Socket.prototype;
  ['CONNECTING', 'OPEN', 'CLOSING', 'CLOSED'].forEach(function (state) { Gate[state] = Socket[state]; });
  window.WebSocket = Gate;
  setInterval(look, 3000);
  window.addEventListener('online', look);
})();`;

const inline = (code) => code.replace(/<\/(script)/gi, '<\\/$1').replace(/<!--/g, '<\\!--');
html = html.replace(/<link rel="preload"[^>]*>\s*/g, '');
once(html, tag[0], 'the script tag');
once(html, '<head>', 'the head');
const copyOf = tag[1].slice('/frontend.'.length, -'.js'.length);
html = html.replace('<head>', () => `<head>\n<script>window.morpionCopy = ${JSON.stringify(copyOf)};</script>`);
html = html.replace(tag[0], () => `<script>${inline(versionHere)}</script>\n<script>${inline(soundsHere)}</script>\n<script type="module">${inline(script)}</script>`);

mkdirSync(dirname(out), { recursive: true });
writeFileSync(out, html);
console.log(`[embed] ${out}: ${(html.length / 1e6).toFixed(1)} MB, frontend ${copyOf}, ${fonts.length} fonts, ${sounds.length} sounds`);
