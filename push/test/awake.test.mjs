// node push/test/awake.test.mjs: when the relay wakes the game's server (push/src/awake.ts), winter and summer. Calls nobody.
import assert from 'node:assert/strict';
import { due, wake } from '../src/awake.ts';

const every5 = (day) => Array.from({ length: 288 }, (_, i) => day + i * 300_000);
const hhmm = (t) => new Date(t).toISOString().slice(11, 16);
const called = (day) => new Set(every5(day).filter(due).map(hhmm));

const winter = called(Date.UTC(2026, 11, 26)); // Paris = UTC + 1: tournaments at 2, 8, 14 and 20 h UTC
for (const h of ['02', '08', '14', '20']) for (const m of ['00', '05', '30', '55']) assert(winter.has(`${h}:${m}`), `winter ${h}:${m}`);
for (const t of ['01:45', '01:50', '01:55', '03:00', '19:45', '05:00', '23:00']) assert(winter.has(t), `winter ${t}`);
for (const t of ['01:40', '03:05', '05:05', '05:45', '12:30']) assert(!winter.has(t), `winter not ${t}`);

const summer = called(Date.UTC(2027, 6, 1)); // UTC + 2: 1, 7, 13 and 19 h UTC
for (const t of ['00:45', '01:00', '01:30', '02:00', '12:45', '19:55']) assert(summer.has(t), `summer ${t}`);
for (const t of ['02:30', '03:30', '20:05']) assert(!summer.has(t), `summer not ${t}`);
assert.equal(winter.size, summer.size);
assert(winter.size < 100, `${winter.size} calls a day`);

const at = Date.UTC(2026, 11, 26, 1, 45);
const answer = (body, status = 200) => async () => new Response(body, { status });
assert.deepEqual(await wake('x', at, answer(JSON.stringify({ tickedAt: at - 3_600_000, players: 2 }))), { at, status: 200, sleptS: 3600, players: 2 });
assert.deepEqual(await wake('x', at, answer('<html>')), { at, status: 200, sleptS: null, players: null });
assert.deepEqual(await wake('x', at, async () => { throw new Error('down'); }), { at, status: 0, sleptS: null, players: null });
console.log('ok', winter.size, 'calls a day');
