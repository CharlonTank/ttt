// node push/test/apple.test.mjs: the Apple token check (push/src/apple.ts) against tokens signed with a key of our
// own, given as "Apple's keys". Never asks Apple.
import assert from 'node:assert/strict';
import { checkAppleToken } from '../src/apple.ts';

const pair = await crypto.subtle.generateKey(
  { name: 'RSASSA-PKCS1-v1_5', modulusLength: 2048, publicExponent: new Uint8Array([1, 0, 1]), hash: 'SHA-256' },
  true,
  ['sign', 'verify'],
);
const jwk = { ...(await crypto.subtle.exportKey('jwk', pair.publicKey)), kid: 'test-key' };
const keys = async () => [jwk];
const now = Date.UTC(2026, 11, 15, 12, 0, 0);
const b64 = (bytes) => Buffer.from(bytes).toString('base64url');

async function token(payload, header = { alg: 'RS256', kid: 'test-key' }) {
  const head = b64(JSON.stringify(header));
  const body = b64(JSON.stringify(payload));
  const sig = await crypto.subtle.sign('RSASSA-PKCS1-v1_5', pair.privateKey, new TextEncoder().encode(`${head}.${body}`));
  return `${head}.${body}.${b64(new Uint8Array(sig))}`;
}

const good = { iss: 'https://appleid.apple.com', aud: 'app.charlon.morpion', exp: now / 1000 + 600, iat: now / 1000, sub: '001234.abcd.0042' };
const check = (t, extra = {}) => checkAppleToken(t, { keys, now, ...extra });

assert.deepEqual(await check(await token(good)), { sub: '001234.abcd.0042' });
assert.deepEqual(await check(await token({ ...good, aud: 'com.mytamalou.game' })), { error: 'audience' });
assert.deepEqual(await check(await token({ ...good, iss: 'https://example.com' })), { error: 'issuer' });
assert.deepEqual(await check(await token({ ...good, exp: now / 1000 - 3600 })), { error: 'expired' });
assert.deepEqual(await check(await token({ ...good, sub: '' })), { error: 'no sub' });
assert.deepEqual(await check(await token(good, { alg: 'HS256', kid: 'test-key' })), { error: 'algorithm' });
assert.deepEqual(await check(await token(good, { alg: 'RS256', kid: 'other' })), { error: 'unknown key' });
const [h, , s] = (await token(good)).split('.');
const forged = `${h}.${b64(JSON.stringify({ ...good, sub: 'someone-else' }))}.${s}`;
assert.deepEqual(await check(forged), { error: 'signature' });
assert.deepEqual(await check('not.a.token'), { error: 'malformed' });
assert.deepEqual(await check(await token(good), { keys: async () => { throw new Error('offline'); } }), { error: 'keys unavailable' });
console.log('apple token check: 10 cases ok');
