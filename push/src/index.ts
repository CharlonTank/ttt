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
// APNs, token-based authentication (Apple's "Establishing a token-based connection to APNs"): a JWT signed ES256 with
// the team's APNs key, {"alg": "ES256", "kid"}, {"iss": team, "iat"}; Apple refuses one older than an hour and one
// renewed more often than every 20 minutes, so one is kept 45 minutes per isolate.
// FCM HTTP v1: the Firebase project's service account (FCM_SERVICE_ACCOUNT, its JSON key) signs an RS256 assertion,
// exchanged at Google's token endpoint for an access token valid an hour, kept 50 minutes per isolate.
// Tokens are never logged.

export interface Env {
  APNS_KEY?: string;
  APNS_KEY_ID?: string;
  FCM_SERVICE_ACCOUNT?: string;
  PUSH_SECRET?: string;
  REPORTS?: KVNamespace;
}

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
    if (request.method !== 'POST' || !['/send', '/report', '/reports/take'].includes(url.pathname)) {
      return json({ error: 'not found' }, 404);
    }
    if (!env.PUSH_SECRET || !(await sameSecret(request.headers.get('authorization') ?? '', `Bearer ${env.PUSH_SECRET}`))) {
      return json({ error: 'unauthorized' }, 401);
    }
    if (url.pathname === '/reports/take') {
      return json({ reports: env.REPORTS ? await takeReports(env.REPORTS) : [] });
    }
    let note: Record<string, unknown>;
    try {
      note = await request.json();
    } catch {
      return json({ error: 'bad json' }, 400);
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
