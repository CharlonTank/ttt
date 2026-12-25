// The game opens and plays without internet: against a bot, or two people on one phone (Charles, 25/12/2026:
// « Offline game doesn't work »). This service worker keeps the last page, its script, the fonts and the sounds.
// With a network nothing changes: the page always comes from the server first, so a new version shows at once.
// Registered by head.html. The iPhone app runs it from the build whose Info.plist lists WKAppBoundDomains.
const CACHE = 'morpion-1';
const ASSETS = [
  '/fonts/press-start-2p-latin.woff2',
  '/fonts/press-start-2p-latin-ext.woff2',
  '/sounds/1.wav',
  '/sounds/2.wav',
  '/sounds/3.wav',
  '/sounds/button-click.wav',
  '/sounds/draw.mp3',
  '/sounds/error.mp3',
  '/sounds/intro.wav',
  '/sounds/lose.wav',
  '/sounds/move-o.mp3',
  '/sounds/move-x.mp3',
  '/sounds/play-online.mp3',
  '/sounds/small-win.mp3',
  '/sounds/sound.wav',
  '/sounds/win.mp3',
  '/sounds/win.wav',
];
const SCRIPT = /\/frontend\.[A-Za-z0-9]+\.js/;

// The page and its script go together: the page is kept only once its script is, then older scripts go away
async function keepPage(response) {
  const html = await response.clone().text();
  const script = (SCRIPT.exec(html) || [])[0];
  if (!script) return;
  const cache = await caches.open(CACHE);
  if (!(await cache.match(script))) await cache.add(script);
  await cache.put('/', new Response(html, { headers: { 'Content-Type': 'text/html; charset=utf-8' } }));
  for (const request of await cache.keys()) {
    const path = new URL(request.url).pathname;
    if (SCRIPT.test(path) && path !== script) await cache.delete(request);
  }
}

self.addEventListener('install', (event) => {
  self.skipWaiting();
  event.waitUntil(
    (async () => {
      const cache = await caches.open(CACHE);
      // One missing sound must not cost the offline game
      await Promise.all(ASSETS.map((path) => cache.add(path).catch(() => {})));
      const page = await fetch('/', { cache: 'no-store' });
      if (page.ok) await keepPage(page);
    })(),
  );
});

self.addEventListener('activate', (event) => {
  event.waitUntil(
    (async () => {
      for (const name of await caches.keys()) if (name.startsWith('morpion-') && name !== CACHE) await caches.delete(name);
      await self.clients.claim();
    })(),
  );
});

self.addEventListener('fetch', (event) => {
  const request = event.request;
  const url = new URL(request.url);
  if (request.method !== 'GET' || url.origin !== self.location.origin) return;

  // A page of the game (the plain pages, /privacy.html and the like, have a dot and stay the browser's)
  if (request.mode === 'navigate') {
    if (/[._]/.test(url.pathname)) return;
    event.respondWith(
      (async () => {
        try {
          const response = await fetch(request);
          if (response.ok) event.waitUntil(keepPage(response.clone()).catch(() => {}));
          return response;
        } catch (e) {
          const kept = await caches.match('/');
          if (kept) return kept;
          throw e;
        }
      })(),
    );
    return;
  }

  // The script's name changes with its content; fonts and sounds don't change
  if (SCRIPT.test(url.pathname) || ASSETS.includes(url.pathname)) {
    event.respondWith(
      (async () => {
        const kept = await caches.match(url.pathname);
        return kept ? ranged(request, kept) : fetch(request);
      })(),
    );
  }
});

// Safari asks for sounds piece by piece (Range) and refuses a whole file as the answer
async function ranged(request, response) {
  const range = /^bytes=(\d+)-(\d*)$/.exec(request.headers.get('range') || '');
  if (!range) return response;
  const body = await response.arrayBuffer();
  const start = Number(range[1]);
  const end = range[2] ? Math.min(Number(range[2]), body.byteLength - 1) : body.byteLength - 1;
  return new Response(body.slice(start, end + 1), {
    status: 206,
    headers: {
      'Content-Type': response.headers.get('Content-Type') || 'application/octet-stream',
      'Content-Range': `bytes ${start}-${end}/${body.byteLength}`,
      'Content-Length': String(end - start + 1),
    },
  });
}
