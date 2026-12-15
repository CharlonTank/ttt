// Sign in with Apple (owner 15/12/2026, as in Tamalou): the identity token the iPhone app gets from Apple's own sheet
// (capacitor/ios/App/App/AppDelegate.swift), checked as Apple's "Verifying a user" says: the RS256 signature against
// Apple's public keys (https://appleid.apple.com/auth/keys, kept a day per isolate, fetched again for an unknown key),
// the issuer https://appleid.apple.com, the audience (the app's bundle id) and the expiry (Apple gives 10 minutes).
// What comes back is `sub`, Apple's stable id for this person and this developer team; the Lamdera backend links it to
// one account (src/Accounts.elm). Tested by push/test/apple.test.mjs with a key of its own.

export const APPLE_ISSUER = 'https://appleid.apple.com';
export const APPLE_AUDIENCE = 'app.charlon.morpion';
const KEYS_URL = 'https://appleid.apple.com/auth/keys';
const KEEP_KEYS_MS = 24 * 3600 * 1000;

export type AppleJwk = { kty: string; kid: string; n: string; e: string; alg?: string; use?: string };
export type AppleCheck = { sub: string } | { error: string };
export type KeySource = (refresh: boolean) => Promise<AppleJwk[]>;

let kept: { at: number; keys: AppleJwk[] } | null = null;

/** Apple's keys, kept a day; `refresh` fetches them again (a token signed with a key we don't have yet). */
export async function appleKeys(refresh: boolean): Promise<AppleJwk[]> {
  if (!refresh && kept && Date.now() - kept.at < KEEP_KEYS_MS) return kept.keys;
  const res = await fetch(KEYS_URL, { headers: { accept: 'application/json' } });
  if (!res.ok) throw new Error(`apple keys ${res.status}`);
  const body = (await res.json()) as { keys?: AppleJwk[] };
  const keys = Array.isArray(body.keys) ? body.keys : [];
  kept = { at: Date.now(), keys };
  return keys;
}

export async function checkAppleToken(
  token: string,
  options: { keys?: KeySource; now?: number; audience?: string } = {},
): Promise<AppleCheck> {
  const parts = token.split('.');
  if (parts.length !== 3 || token.length > 8000) return { error: 'malformed' };
  let header: Record<string, unknown>;
  let payload: Record<string, unknown>;
  let signature: Uint8Array;
  try {
    header = JSON.parse(base64UrlText(parts[0]));
    payload = JSON.parse(base64UrlText(parts[1]));
    signature = base64UrlBytes(parts[2]);
  } catch {
    return { error: 'malformed' };
  }
  if (header.alg !== 'RS256' || typeof header.kid !== 'string') return { error: 'algorithm' };
  const keys = options.keys ?? appleKeys;
  let jwk: AppleJwk | undefined;
  try {
    jwk = (await keys(false)).find((k) => k.kid === header.kid) ?? (await keys(true)).find((k) => k.kid === header.kid);
  } catch {
    return { error: 'keys unavailable' };
  }
  if (!jwk) return { error: 'unknown key' };
  const key = await crypto.subtle.importKey(
    'jwk',
    { kty: jwk.kty, n: jwk.n, e: jwk.e, alg: 'RS256', ext: true },
    { name: 'RSASSA-PKCS1-v1_5', hash: 'SHA-256' },
    false,
    ['verify'],
  );
  const signed = new TextEncoder().encode(`${parts[0]}.${parts[1]}`);
  if (!(await crypto.subtle.verify('RSASSA-PKCS1-v1_5', key, signature, signed))) return { error: 'signature' };
  if (payload.iss !== APPLE_ISSUER) return { error: 'issuer' };
  const audience = options.audience ?? APPLE_AUDIENCE;
  const aud = payload.aud;
  if (!(aud === audience || (Array.isArray(aud) && aud.includes(audience)))) return { error: 'audience' };
  const now = (options.now ?? Date.now()) / 1000;
  if (typeof payload.exp !== 'number' || payload.exp < now - 60) return { error: 'expired' };
  if (typeof payload.sub !== 'string' || payload.sub === '' || payload.sub.length > 255) return { error: 'no sub' };
  return { sub: payload.sub };
}

function base64UrlBytes(part: string): Uint8Array {
  const b64 = part.replace(/-/g, '+').replace(/_/g, '/') + '='.repeat((4 - (part.length % 4)) % 4);
  const bin = atob(b64);
  const bytes = new Uint8Array(bin.length);
  for (let i = 0; i < bin.length; i++) bytes[i] = bin.charCodeAt(i);
  return bytes;
}

function base64UrlText(part: string): string {
  return new TextDecoder().decode(base64UrlBytes(part));
}
