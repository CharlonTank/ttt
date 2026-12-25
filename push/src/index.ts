// The notification relay of Ultimate Morpion (app.charlon.morpion): the Lamdera backend posts a notification, this
// Worker sends it to Apple (APNs, iPhone) or Google (FCM, Android). Lamdera can do neither itself: APNs wants an
// ES256 JWT over HTTP/2, FCM an OAuth token signed RS256. Adapted from Tamalou's sender
// (tamalou-v2/cloud/src/worker/push.ts).
//
//   POST /send   authorization: Bearer <PUSH_SECRET>
//                {"token", "env": "prod" | "dev" (APNs) | "fcm", "title", "body", "kind", "url"?, "collapse"?,
//                 "ttl_s"?, "priority"? (10 at once, 5 when it suits the phone)}
//             -> {"result": "sent" | "dead" | "failed", "status"?, "reason"?}
//   "dead": the service will never deliver to this token again (app removed, token replaced): the backend forgets it.
//
//   POST /report        same authorization, {"name", "reason", "from", "target"}: a player's report (Ladder.report),
//                       kept 30 days in KV until taken.
//   POST /reports/take  same authorization -> {"reports": [...]}, removed once read: the PC's sentinel takes them every
//                       hour and tells the developer on Telegram (scripts/sentinelle/sentinelle.mjs).
//
// Shake the phone to say what's wrong (src/Feedback.elm, Charles 15/12/2026, as in Tamalou):
//   POST /feedback        same authorization, {"id", "name", "signedIn", "trusted", "text", "context", "shot", "at"} from
//                         the Lamdera backend: kept for the PC (30 days), its picture 90 days.
//   POST /feedbacks/take  -> {"feedbacks": [...]} (without the picture, "hasShot"), removed once read: the PC's
//                         scripts/retours.py takes them every minute.
//   POST /feedback/shot   {"id"} -> the picture, a JPEG data URL as text ("" when gone).
//
// The iPhone app for friends, without the App Store (ad hoc, as Memzy/retiens does; Charles 15/12/2026):
//   GET  /install                      public: the install page (itms-services), for whoever already gave their iPhone's
//                                      identifier; the in-app "New update" window opens it (src/AppVersions.elm).
//   GET  /install/manifest.plist, /install/morpion.ipa   what iOS downloads (the IPA in KV, key "ipa").
//   GET  /iphone/<IPHONE_KEY>          the link Charles gives: 1. give the iPhone's identifier (a Profile Service
//                                      profile, /iphone/<key>/morpion.mobileconfig, which posts it to …/retour),
//                                      2. Developer Mode if asked, 3. install. IPHONE_KEY is a secret: each identifier
//                                      takes one of the team's 100 iPhone slots a year.
//   POST /devices         authorization -> {"devices": [{udid, product, version, at}]}: identifiers not yet registered.
//   POST /devices/done    {"udids": [...]}: registered with Apple by scripts/adhoc.py.
//   POST /ipa             the IPA as the body, headers x-version and x-build: the build on the install page.
//
// Sign in with Apple (src/Accounts.elm, Charles 15/12/2026, as in Tamalou):
//   POST /apple           same authorization, {"token"}: the identity token the iPhone app got from Apple's sheet ->
//                         {"sub"} once checked (src/apple.ts), else 400 {"error"}.
//
// APNs, token-based authentication (Apple's "Establishing a token-based connection to APNs"): a JWT signed ES256 with
// the team's APNs key, {"alg": "ES256", "kid"}, {"iss": team, "iat"}; Apple refuses one older than an hour and one
// renewed more often than every 20 minutes, so one is kept 45 minutes per isolate.
// FCM HTTP v1: the Firebase project's service account (FCM_SERVICE_ACCOUNT, its JSON key) signs an RS256 assertion,
// exchanged at Google's token endpoint for an access token valid an hour, kept 50 minutes per isolate.
// Tokens are never logged.

import { due, wake, type Wake } from './awake';
import { checkAppleToken } from './apple';

export interface Env {
  APNS_KEY?: string;
  APNS_KEY_ID?: string;
  FCM_SERVICE_ACCOUNT?: string;
  PUSH_SECRET?: string;
  IPHONE_KEY?: string;
  REPORTS?: KVNamespace;
}

const GAME_AWAKE = 'https://morpion.lamdera.app/_r/awake';
const TEAM_ID = 'ARMKV2N3T8';
const TOPIC = 'app.charlon.morpion';
const SOUND = 'morpion.caf'; // in the app's bundle (capacitor/ios/App/App/morpion.caf)
const HOSTS: Record<string, string> = { prod: 'https://api.push.apple.com', dev: 'https://api.sandbox.push.apple.com' };
const DEAD_REASONS = ['BadDeviceToken', 'DeviceTokenNotForTopic', 'Unregistered'];
const JWT_TTL_MS = 45 * 60 * 1000;
// Android: the channel the app creates (elm-pkg-js/native.js) with the sound res/raw/morpion.ogg
const FCM_CHANNEL = 'morpion';
const FCM_SOUND = 'morpion';
const FCM_TOKEN_TTL_MS = 50 * 60 * 1000;

let cached: { kid: string; jwt: string; at: number } | null = null;
let fcmCached: { email: string; token: string; at: number } | null = null;

export default {
  /** Every five minutes (wrangler.jsonc): wakes the game's server when something is due (awake.ts), and keeps the last calls. */
  async scheduled(event: ScheduledController, env: Env): Promise<void> {
    if (!due(event.scheduledTime)) return;
    const call = await wake(GAME_AWAKE, Date.now());
    console.log('awake', JSON.stringify(call));
    if (!env.REPORTS) return;
    const before = ((await env.REPORTS.get('awake', 'json')) as Wake[] | null) ?? [];
    await env.REPORTS.put('awake', JSON.stringify([call, ...before].slice(0, 100)));
  },

  async fetch(request: Request, env: Env): Promise<Response> {
    const url = new URL(request.url);
    if (request.method === 'GET' && url.pathname === '/') {
      return json({
        ok: true,
        apns: Boolean(env.APNS_KEY && env.APNS_KEY_ID),
        fcm: Boolean(env.FCM_SERVICE_ACCOUNT),
        secret: Boolean(env.PUSH_SECRET),
      });
    }
    if (request.method === 'GET' && url.pathname.startsWith('/install')) {
      return install(url, env);
    }
    if (url.pathname.startsWith('/iphone/')) {
      return iphone(request, url, env);
    }
    const authorized = ['/send', '/apple', '/report', '/reports/take', '/feedback', '/feedbacks/take', '/feedback/shot', '/devices', '/devices/done', '/ipa'];
    if (request.method !== 'POST' || !authorized.includes(url.pathname)) {
      return json({ error: 'not found' }, 404);
    }
    if (!env.PUSH_SECRET || !(await sameSecret(request.headers.get('authorization') ?? '', `Bearer ${env.PUSH_SECRET}`))) {
      return json({ error: 'unauthorized' }, 401);
    }
    if (url.pathname === '/reports/take') {
      return json({ reports: env.REPORTS ? await takeReports(env.REPORTS) : [] });
    }
    if (url.pathname === '/apple') {
      let body: Record<string, unknown>;
      try {
        body = await request.json();
      } catch {
        return json({ error: 'bad json' }, 400);
      }
      const checked = await checkAppleToken(String(body.token ?? ''));
      return json(checked, 'sub' in checked ? 200 : 400);
    }
    if (!env.REPORTS && url.pathname !== '/send' && url.pathname !== '/report') {
      return json({ error: 'no store' }, 500);
    }
    const store = env.REPORTS as KVNamespace;
    if (url.pathname === '/feedbacks/take') {
      return json({ feedbacks: await takePrefix(store, 'f:') });
    }
    if (url.pathname === '/devices') {
      const list = await store.list({ prefix: 'd:' });
      const devices: unknown[] = [];
      for (const key of list.keys) {
        const value = await store.get(key.name);
        if (value) devices.push(JSON.parse(value));
      }
      return json({ devices });
    }
    if (url.pathname === '/ipa') {
      const bytes = await request.arrayBuffer();
      if (bytes.byteLength < 1000 || bytes.byteLength > 25 * 1024 * 1024) return json({ error: 'size' }, 400);
      const meta = { version: (request.headers.get('x-version') || '1.0').slice(0, 20), build: (request.headers.get('x-build') || '0').slice(0, 20), at: new Date().toISOString() };
      await store.put('ipa', bytes, { metadata: meta });
      return json({ result: 'kept', ...meta, size: bytes.byteLength });
    }
    let note: Record<string, unknown>;
    try {
      note = await request.json();
    } catch {
      return json({ error: 'bad json' }, 400);
    }
    if (url.pathname === '/feedback') {
      const id = Math.floor(Number(note.id));
      if (!Number.isFinite(id) || id < 1) return json({ error: 'bad id' }, 400);
      const shot = typeof note.shot === 'string' && note.shot.startsWith('data:image/jpeg;base64,') && note.shot.length <= 700000 ? note.shot : '';
      const entry = {
        id,
        name: String(note.name ?? '').slice(0, 64),
        signedIn: note.signedIn === true,
        trusted: note.trusted === true,
        text: String(note.text ?? '').slice(0, 2000),
        context: String(note.context ?? '').slice(0, 4000),
        hasShot: shot !== '',
        at: Math.floor(Number(note.at)) || Date.now(),
      };
      if (shot) await store.put(`s:${id}`, shot, { expirationTtl: 90 * 24 * 3600 });
      await store.put(`f:${String(id).padStart(9, '0')}`, JSON.stringify(entry), { expirationTtl: 30 * 24 * 3600 });
      return json({ result: 'kept' });
    }
    if (url.pathname === '/feedback/shot') {
      return new Response((await store.get(`s:${Math.floor(Number(note.id))}`)) ?? '', { headers: { 'content-type': 'text/plain' } });
    }
    if (url.pathname === '/devices/done') {
      const udids = Array.isArray(note.udids) ? note.udids.map(String) : [];
      for (const udid of udids) await store.delete(`d:${udid}`);
      return json({ result: 'done', count: udids.length });
    }
    if (url.pathname === '/report') {
      if (!env.REPORTS) return json({ result: 'failed', reason: 'no store' });
      const clip = (v: unknown) => String(v ?? '').slice(0, 64);
      const report = { name: clip(note.name), reason: clip(note.reason), from: clip(note.from), target: clip(note.target), at: new Date().toISOString() };
      await env.REPORTS.put(`r:${Date.now()}:${crypto.randomUUID().slice(0, 8)}`, JSON.stringify(report), { expirationTtl: 30 * 24 * 3600 });
      return json({ result: 'kept' });
    }
    if (note.env === 'fcm') {
      return json(env.FCM_SERVICE_ACCOUNT ? await sendFcm(env.FCM_SERVICE_ACCOUNT, note) : { result: 'failed', reason: 'no FCM key' });
    }
    if (!env.APNS_KEY || !env.APNS_KEY_ID) {
      return json({ result: 'failed', reason: 'no APNs key' });
    }
    return json(await send(env, note));
  },
};

async function takePrefix(store: KVNamespace, prefix: string): Promise<unknown[]> {
  const list = await store.list({ prefix });
  const items: unknown[] = [];
  for (const key of list.keys) {
    const value = await store.get(key.name);
    if (value) items.push(JSON.parse(value));
    await store.delete(key.name);
  }
  return items;
}

// THE IPHONE APP FOR FRIENDS (ad hoc), adapted from Memzy's (retiens/server/src/index.js, install() and udid())

const BUNDLE = 'app.charlon.morpion';

function page(title: string, body: string): Response {
  const html = `<!doctype html><html lang="fr"><head><meta charset="utf-8"><meta name="viewport" content="width=device-width,initial-scale=1">
<title>${title}</title><style>
body{font-family:-apple-system,system-ui,sans-serif;max-width:560px;margin:0 auto;padding:28px 20px 60px;background:#f0f4f8;color:#1b2733;line-height:1.5}
h1{font-size:1.6em;margin:.2em 0 .4em}h2{font-size:1.1em;margin:1.6em 0 .3em}
.btn{display:block;text-align:center;background:#1F6FB2;color:#fff;text-decoration:none;font-weight:700;font-size:1.15em;padding:16px;border-radius:14px;margin:14px 0}
.note{opacity:.75;font-size:.92em}ol{padding-left:1.2em}li{margin:.35em 0}hr{border:none;border-top:1px solid #c9d4df;margin:32px 0}
@media (prefers-color-scheme:dark){body{background:#111a22;color:#e6edf3}hr{border-color:#2b3a47}}
</style></head><body>${body}</body></html>`;
  return new Response(html, { headers: { 'content-type': 'text/html; charset=utf-8', 'cache-control': 'no-store' } });
}

async function install(url: URL, env: Env): Promise<Response> {
  const base = `${url.origin}/install`;
  const store = env.REPORTS;
  if (url.pathname === '/install/morpion.ipa') {
    const ipa = store ? await store.get('ipa', 'arrayBuffer') : null;
    if (!ipa) return new Response('not yet', { status: 404 });
    return new Response(ipa, { headers: { 'content-type': 'application/octet-stream', 'cache-control': 'no-store' } });
  }
  const meta = store ? ((await store.getWithMetadata('ipa', 'stream')).metadata as { version?: string; build?: string } | null) : null;
  if (url.pathname === '/install/manifest.plist') {
    const plist = `<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0"><dict><key>items</key><array><dict>
<key>assets</key><array><dict><key>kind</key><string>software-package</string><key>url</key><string>${base}/morpion.ipa</string></dict></array>
<key>metadata</key><dict><key>bundle-identifier</key><string>${BUNDLE}</string><key>bundle-version</key><string>${meta?.version || '1.0'}</string>
<key>kind</key><string>software</string><key>title</key><string>Ultimate Morpion</string></dict>
</dict></array></dict></plist>`;
    return new Response(plist, { headers: { 'content-type': 'text/xml; charset=utf-8', 'cache-control': 'no-store' } });
  }
  const link = `itms-services://?action=download-manifest&url=${encodeURIComponent(`${base}/manifest.plist`)}`;
  return page(
    'Ultimate Morpion',
    `<h1>Ultimate Morpion</h1>
<p>Installation directe sur ton iPhone, sans l'App Store.</p>
${meta ? `<a class="btn" href="${link}">Installer Ultimate Morpion</a>` : '<p><b>Pas encore prêt : reviens un peu plus tard.</b></p>'}
<p class="note">Ouvre cette page dans Safari. Après « Installer », l'icône apparaît sur l'écran d'accueil.</p>
<p class="note">Si l'iPhone demande le mode développeur : Réglages › Confidentialité et sécurité › Mode développeur (tout en bas), active-le, l'iPhone redémarre, puis confirme « Activer » avec ton code. S'il demande d'attendre une heure (protection en cas de vol), c'est normal : attends l'heure, puis recommence.</p>
<p class="note">Rien ne s'installe ? Ton iPhone n'est pas encore enregistré : demande le lien d'inscription à Charles.</p>
<hr>
<p>Direct install on your iPhone, without the App Store.</p>
${meta ? `<a class="btn" href="${link}">Install Ultimate Morpion</a>` : '<p><b>Not ready yet: come back a bit later.</b></p>'}
<p class="note">Open this page in Safari. After "Install", the icon appears on the home screen. If the iPhone asks for Developer Mode: Settings › Privacy &amp; Security › Developer Mode (at the bottom), turn it on, the iPhone restarts, then confirm "Turn On" with your passcode. If it asks you to wait an hour (Stolen Device Protection), that's normal: wait, then try again. Nothing installs? Your iPhone isn't registered yet: ask Charles for the sign-up link.</p>`,
  );
}

async function iphone(request: Request, url: URL, env: Env): Promise<Response> {
  const parts = url.pathname.split('/');
  const key = parts[2] ?? '';
  if (!env.IPHONE_KEY || !env.REPORTS || !(await sameSecret(key, env.IPHONE_KEY))) {
    return new Response('not found', { status: 404 });
  }
  const base = `${url.origin}/iphone/${key}`;
  const what = parts[3] ?? '';
  if (request.method === 'POST' && what === 'retour') {
    // iOS posts the signed plist of the Profile Service: UDID, PRODUCT, VERSION
    const text = await request.text();
    const plist = text.slice(Math.max(0, text.indexOf('<?xml')), text.indexOf('</plist>') + 8);
    const field = (name: string) => (new RegExp(`<key>${name}</key>\\s*<string>([^<]{1,80})</string>`).exec(plist) || [])[1] || '';
    const udid = field('UDID');
    if (/^[0-9A-Fa-f-]{20,60}$/.test(udid)) {
      await env.REPORTS.put(`d:${udid}`, JSON.stringify({ udid, product: field('PRODUCT'), version: field('VERSION'), at: new Date().toISOString() }), { expirationTtl: 30 * 24 * 3600 });
    }
    return Response.redirect(`${base}/merci`, 301);
  }
  if (what === 'morpion.mobileconfig') {
    const profile = `<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0"><dict>
<key>PayloadContent</key><dict><key>URL</key><string>${base}/retour</string>
<key>DeviceAttributes</key><array><string>UDID</string><string>PRODUCT</string><string>VERSION</string></array></dict>
<key>PayloadOrganization</key><string>Ultimate Morpion</string><key>PayloadDisplayName</key><string>Ultimate Morpion</string>
<key>PayloadDescription</key><string>Envoie l'identifiant de cet iPhone pour pouvoir installer Ultimate Morpion. Rien n'est installé. / Sends this iPhone's identifier so Ultimate Morpion can be installed. Nothing is installed.</string>
<key>PayloadVersion</key><integer>1</integer><key>PayloadUUID</key><string>7d1c4a52-3f0e-4c41-9a51-6b0f1e2d9c3a</string>
<key>PayloadIdentifier</key><string>${BUNDLE}.udid</string><key>PayloadType</key><string>Profile Service</string>
</dict></plist>`;
    return new Response(profile, { headers: { 'content-type': 'application/x-apple-aspen-config', 'cache-control': 'no-store' } });
  }
  if (what === 'merci') {
    return page(
      'Ultimate Morpion',
      `<h1>Merci !</h1><p>Ton iPhone est noté. L'appli sera prête pour lui dans une heure environ : en attendant, fais l'étape 2 si tu ne l'as pas faite, puis reviens sur ce lien et touche « Installer ».</p>
<a class="btn" href="${base}">Revenir aux étapes</a><hr><p>Thanks! Your iPhone is noted. The app will be ready for it in about an hour: come back to this link and tap "Install".</p>`,
    );
  }
  return page(
    'Ultimate Morpion sur iPhone',
    `<h1>Ultimate Morpion sur ton iPhone</h1>
<p>L'appli est encore en test, donnée seulement à des proches : elle s'installe depuis ce lien, pas depuis l'App Store. Ouvre cette page dans <b>Safari</b>.</p>
<h2>1. Enregistre ton iPhone</h2>
<a class="btn" href="${base}/morpion.mobileconfig">Donner l'identifiant de mon iPhone</a>
<ol><li>Touche le bouton, puis « Autoriser ».</li><li>Ouvre Réglages : « Profil téléchargé » apparaît tout en haut.</li><li>Touche « Installer » et tape ton code. Rien n'est installé : l'iPhone envoie juste son identifiant.</li></ol>
<h2>2. Active le mode développeur</h2>
<p>Réglages › Confidentialité et sécurité › Mode développeur (tout en bas) : active-le, l'iPhone redémarre, puis confirme « Activer » avec ton code. Si tu ne vois pas « Mode développeur », passe à l'étape 3 : l'iPhone te le demandera au premier lancement.</p>
<p class="note">Si l'iPhone demande d'attendre une heure (protection en cas de vol), c'est normal, c'est pour être sûr que ce n'est pas un piratage : attends l'heure, puis reviens activer le mode.</p>
<h2>3. Installe l'appli</h2>
<p>Environ une heure après l'étape 1 (le temps de préparer l'appli pour ton iPhone) :</p>
<a class="btn" href="${url.origin}/install">Installer Ultimate Morpion</a>
<hr>
<h1>Ultimate Morpion on your iPhone</h1>
<p>The app is still in testing, for friends only: it installs from this link, not from the App Store. Open this page in <b>Safari</b>.</p>
<h2>1. Register your iPhone</h2><a class="btn" href="${base}/morpion.mobileconfig">Give my iPhone's identifier</a>
<p>Tap the button, then "Allow". Open Settings: "Profile Downloaded" shows at the top. Tap "Install" and enter your passcode. Nothing is installed: the iPhone only sends its identifier.</p>
<h2>2. Turn on Developer Mode</h2><p>Settings › Privacy &amp; Security › Developer Mode (at the bottom): turn it on, the iPhone restarts, then confirm "Turn On". Don't see it? Go to step 3: the iPhone will ask at first launch. If it asks you to wait an hour (Stolen Device Protection), that's normal: wait, then come back.</p>
<h2>3. Install the app</h2><p>About an hour after step 1:</p><a class="btn" href="${url.origin}/install">Install Ultimate Morpion</a>`,
  );
}

async function takeReports(store: KVNamespace): Promise<unknown[]> {
  const list = await store.list({ prefix: 'r:' });
  const reports: unknown[] = [];
  for (const key of list.keys) {
    const value = await store.get(key.name);
    if (value) reports.push(JSON.parse(value));
    await store.delete(key.name);
  }
  return reports;
}

async function sendFcm(serviceAccount: string, note: Record<string, unknown>): Promise<Record<string, unknown>> {
  const token = String(note.token ?? '');
  if (!/^[A-Za-z0-9_:-]{100,4096}$/.test(token)) {
    return { result: 'dead', reason: 'not an FCM token' };
  }
  let account: { project_id: string; client_email: string; private_key: string };
  let access: string;
  try {
    account = JSON.parse(serviceAccount);
    access = await fcmAccessToken(account);
  } catch (e) {
    console.log(`[push] no FCM access token: ${String(e).slice(0, 200)}`);
    return { result: 'failed', reason: 'fcm auth' };
  }
  const urgent = note.priority !== 5;
  const ttl = Math.max(0, Math.floor(Number(note.ttl_s ?? 0)));
  const collapse = String(note.collapse ?? '').slice(0, 64);
  const title = String(note.title ?? '');
  const body = String(note.body ?? '');
  const kind = String(note.kind ?? '');
  const message = {
    token,
    notification: { title, body },
    data: { kind, url: String(note.url ?? '') },
    android: {
      priority: urgent ? 'HIGH' : 'NORMAL',
      ttl: `${ttl}s`,
      ...(collapse !== '' ? { collapse_key: collapse } : {}),
      notification: {
        channel_id: FCM_CHANNEL,
        sound: FCM_SOUND,
        icon: 'ic_stat_morpion',
        color: '#1F6FB2',
        ...(collapse !== '' ? { tag: collapse } : {}),
      },
    },
  };
  let res: Response;
  try {
    res = await fetch(`https://fcm.googleapis.com/v1/projects/${account.project_id}/messages:send`, {
      method: 'POST',
      headers: { authorization: `Bearer ${access}`, 'content-type': 'application/json' },
      body: JSON.stringify({ message }),
    });
  } catch {
    console.log(`[push] ${kind} not sent: FCM could not be reached`);
    return { result: 'failed', reason: 'unreachable' };
  }
  if (res.status === 200) {
    return { result: 'sent' };
  }
  let reason = '';
  let detail = '';
  try {
    const err = (await res.json()) as { error?: { status?: string; message?: string; details?: { errorCode?: string }[] } };
    reason = err?.error?.details?.find((d) => typeof d?.errorCode === 'string')?.errorCode ?? err?.error?.status ?? '';
    detail = String(err?.error?.message ?? '');
  } catch {
    reason = '';
  }
  if (res.status === 401) {
    fcmCached = null;
  }
  // UNREGISTERED: the app was removed or the token replaced. INVALID_ARGUMENT only when it is about the token: the
  // same code for a malformed message must not make the backend forget good tokens.
  if (reason === 'UNREGISTERED' || (res.status === 400 && reason === 'INVALID_ARGUMENT' && /registration token/i.test(detail))) {
    return { result: 'dead', status: res.status, reason };
  }
  console.log(`[push] ${kind} not sent: FCM answered ${res.status} ${reason} ${detail.slice(0, 200)}`);
  return { result: 'failed', status: res.status, reason };
}

async function fcmAccessToken(account: { client_email: string; private_key: string }): Promise<string> {
  const now = Date.now();
  if (fcmCached && fcmCached.email === account.client_email && now - fcmCached.at < FCM_TOKEN_TTL_MS) {
    return fcmCached.token;
  }
  const b64 = account.private_key.replace(/\\n/g, '\n').replace(/-----(BEGIN|END) PRIVATE KEY-----/g, '').replace(/\s+/g, '');
  const der = Uint8Array.from(atob(b64), (c) => c.charCodeAt(0));
  const key = await crypto.subtle.importKey('pkcs8', der, { name: 'RSASSA-PKCS1-v1_5', hash: 'SHA-256' }, false, ['sign']);
  const enc = new TextEncoder();
  const iat = Math.floor(now / 1000);
  const head = b64url(enc.encode(JSON.stringify({ alg: 'RS256', typ: 'JWT' })));
  const claims = b64url(
    enc.encode(
      JSON.stringify({
        iss: account.client_email,
        scope: 'https://www.googleapis.com/auth/firebase.messaging',
        aud: 'https://oauth2.googleapis.com/token',
        iat,
        exp: iat + 3600,
      }),
    ),
  );
  const sig = await crypto.subtle.sign('RSASSA-PKCS1-v1_5', key, enc.encode(`${head}.${claims}`));
  const assertion = `${head}.${claims}.${b64url(new Uint8Array(sig))}`;
  const res = await fetch('https://oauth2.googleapis.com/token', {
    method: 'POST',
    headers: { 'content-type': 'application/x-www-form-urlencoded' },
    body: `grant_type=${encodeURIComponent('urn:ietf:params:oauth:grant-type:jwt-bearer')}&assertion=${assertion}`,
  });
  const out = (await res.json()) as { access_token?: string; error?: string };
  if (!res.ok || !out.access_token) {
    throw new Error(`token endpoint ${res.status} ${out.error ?? ''}`);
  }
  fcmCached = { email: account.client_email, token: out.access_token, at: now };
  return out.access_token;
}

async function send(env: Env, note: Record<string, unknown>): Promise<Record<string, unknown>> {
  const token = String(note.token ?? '');
  const host = HOSTS[String(note.env ?? 'prod')];
  if (host === undefined || !/^[0-9a-f]{32,200}$/i.test(token)) {
    return { result: 'dead', reason: 'not an APNs token' };
  }
  let jwt: string;
  try {
    jwt = await providerToken(env.APNS_KEY!, env.APNS_KEY_ID!.trim());
  } catch {
    console.log('[push] the APNs key could not sign (APNS_KEY is not an EC P-256 .p8 key?)');
    return { result: 'failed', reason: 'key' };
  }
  const nowS = Math.floor(Date.now() / 1000);
  const headers: Record<string, string> = {
    authorization: `bearer ${jwt}`,
    'apns-topic': TOPIC,
    'apns-push-type': 'alert',
    'apns-priority': note.priority === 5 ? '5' : '10',
    'apns-expiration': String(nowS + Math.max(0, Math.floor(Number(note.ttl_s ?? 0)))),
    'content-type': 'application/json',
  };
  const collapse = String(note.collapse ?? '');
  if (collapse !== '') {
    headers['apns-collapse-id'] = collapse.slice(0, 64);
  }
  const payload = {
    aps: { alert: { title: String(note.title ?? ''), body: String(note.body ?? '') }, sound: SOUND },
    kind: String(note.kind ?? ''),
    url: String(note.url ?? ''),
  };
  let res: Response;
  try {
    res = await fetch(`${host}/3/device/${token}`, { method: 'POST', headers, body: JSON.stringify(payload) });
  } catch {
    console.log(`[push] ${payload.kind} not sent: APNs could not be reached`);
    return { result: 'failed', reason: 'unreachable' };
  }
  if (res.status === 200) {
    return { result: 'sent' };
  }
  let reason = '';
  try {
    const body = (await res.json()) as { reason?: unknown };
    reason = typeof body?.reason === 'string' ? body.reason : '';
  } catch {
    reason = '';
  }
  if (res.status === 403 && (reason === 'ExpiredProviderToken' || reason === 'InvalidProviderToken')) {
    cached = null;
  }
  if (res.status === 410 || (res.status === 400 && DEAD_REASONS.includes(reason))) {
    return { result: 'dead', status: res.status, reason };
  }
  console.log(`[push] ${payload.kind} not sent: APNs answered ${res.status} ${reason}`);
  return { result: 'failed', status: res.status, reason };
}

async function providerToken(pem: string, kid: string): Promise<string> {
  const now = Date.now();
  if (cached && cached.kid === kid && now - cached.at < JWT_TTL_MS) {
    return cached.jwt;
  }
  const b64 = pem.replace(/\\n/g, '\n').replace(/-----(BEGIN|END) PRIVATE KEY-----/g, '').replace(/\s+/g, '');
  const der = Uint8Array.from(atob(b64), (c) => c.charCodeAt(0));
  const key = await crypto.subtle.importKey('pkcs8', der, { name: 'ECDSA', namedCurve: 'P-256' }, false, ['sign']);
  const enc = new TextEncoder();
  const head = b64url(enc.encode(JSON.stringify({ alg: 'ES256', kid })));
  const claims = b64url(enc.encode(JSON.stringify({ iss: TEAM_ID, iat: Math.floor(now / 1000) })));
  // WebCrypto's ECDSA signature is r || s (64 bytes), exactly a JWS ES256 signature (RFC 7518 §3.4)
  const sig = await crypto.subtle.sign({ name: 'ECDSA', hash: 'SHA-256' }, key, enc.encode(`${head}.${claims}`));
  const jwt = `${head}.${claims}.${b64url(new Uint8Array(sig))}`;
  cached = { kid, jwt, at: now };
  return jwt;
}

function b64url(bytes: Uint8Array): string {
  let bin = '';
  for (const b of bytes) bin += String.fromCharCode(b);
  return btoa(bin).replace(/\+/g, '-').replace(/\//g, '_').replace(/=+$/, '');
}

/** Constant-time comparison of the two strings' SHA-256. */
async function sameSecret(a: string, b: string): Promise<boolean> {
  const enc = new TextEncoder();
  const [ha, hb] = await Promise.all([crypto.subtle.digest('SHA-256', enc.encode(a)), crypto.subtle.digest('SHA-256', enc.encode(b))]);
  const x = new Uint8Array(ha);
  const y = new Uint8Array(hb);
  let diff = 0;
  for (let i = 0; i < x.length; i++) diff |= x[i] ^ y[i];
  return diff === 0;
}

function json(body: unknown, status = 200): Response {
  return new Response(JSON.stringify(body), { status, headers: { 'content-type': 'application/json' } });
}
