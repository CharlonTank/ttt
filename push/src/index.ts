// The notification relay of Ultimate Morpion (app.charlon.morpion): the Lamdera backend posts a notification, this
// Worker signs Apple's provider token and sends it to APNs over HTTP/2. Adapted from Tamalou's sender
// (tamalou-v2/cloud/src/worker/push.ts).
//
//   POST /send   authorization: Bearer <PUSH_SECRET>
//                {"token": "<hex>", "env": "prod" | "dev", "title", "body", "kind", "url"?, "collapse"?,
//                 "ttl_s"?, "priority"? (10 at once, 5 when it suits the phone)}
//             -> {"result": "sent" | "dead" | "failed", "status"?, "reason"?}
//   "dead": Apple will never deliver to this token again (app removed, token replaced): the backend forgets it.
//
// Token-based authentication (Apple's "Establishing a token-based connection to APNs"): a JWT signed ES256 with the
// team's APNs key, {"alg": "ES256", "kid"}, {"iss": team, "iat"}; Apple refuses one older than an hour and one renewed
// more often than every 20 minutes, so one is kept 45 minutes per isolate. Tokens are never logged.

export interface Env {
  APNS_KEY?: string;
  APNS_KEY_ID?: string;
  PUSH_SECRET?: string;
}

const TEAM_ID = 'ARMKV2N3T8';
const TOPIC = 'app.charlon.morpion';
const SOUND = 'morpion.caf'; // in the app's bundle (capacitor/ios/App/App/morpion.caf)
const HOSTS: Record<string, string> = { prod: 'https://api.push.apple.com', dev: 'https://api.sandbox.push.apple.com' };
const DEAD_REASONS = ['BadDeviceToken', 'DeviceTokenNotForTopic', 'Unregistered'];
const JWT_TTL_MS = 45 * 60 * 1000;

let cached: { kid: string; jwt: string; at: number } | null = null;

export default {
  async fetch(request: Request, env: Env): Promise<Response> {
    const url = new URL(request.url);
    if (request.method === 'GET' && url.pathname === '/') {
      return json({ ok: true, apns: Boolean(env.APNS_KEY && env.APNS_KEY_ID), secret: Boolean(env.PUSH_SECRET) });
    }
    if (request.method !== 'POST' || url.pathname !== '/send') {
      return json({ error: 'not found' }, 404);
    }
    if (!env.PUSH_SECRET || !(await sameSecret(request.headers.get('authorization') ?? '', `Bearer ${env.PUSH_SECRET}`))) {
      return json({ error: 'unauthorized' }, 401);
    }
    if (!env.APNS_KEY || !env.APNS_KEY_ID) {
      return json({ result: 'failed', reason: 'no APNs key' });
    }
    let note: Record<string, unknown>;
    try {
      note = await request.json();
    } catch {
      return json({ error: 'bad json' }, 400);
    }
    return json(await send(env, note));
  },
};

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
