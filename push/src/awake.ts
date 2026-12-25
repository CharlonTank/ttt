/**
 * The game's server stops ticking when nobody has been connected for a while. Called every five minutes, this wakes it
 * when something is due: from a quarter of an hour before each tournament (those who signed up are told ten minutes
 * before) to its end, and once an hour for the reminders to players long gone (Ladder.reminders). The rest of the time
 * it is left asleep.
 */
const TOURNAMENT_HOURS = [3, 9, 15, 21]; // in Paris, as src/Tournament/Rules.elm
const BEFORE_MIN = 15;
const LASTS_MIN = 60;

const paris = new Intl.DateTimeFormat('en-GB', { timeZone: 'Europe/Paris', hour: '2-digit', minute: '2-digit', hourCycle: 'h23' });

export function due(at: number): boolean {
  const [hour, minute] = paris.format(at).split(':').map(Number);
  const now = hour * 60 + minute;
  const tournament = TOURNAMENT_HOURS.some((h) => now >= h * 60 - BEFORE_MIN && now <= h * 60 + LASTS_MIN);
  return tournament || minute < 5;
}

export type Wake = { at: number; status: number; sleptS: number | null; players: number | null };

/** Calls the server; `sleptS` is the time since its last tick, which says whether it was asleep. */
export async function wake(url: string, at: number, ask: typeof fetch = fetch): Promise<Wake> {
  try {
    const res = await ask(url, { method: 'POST', headers: { 'content-type': 'application/json' }, body: '{}', signal: AbortSignal.timeout(20_000) });
    const answer = (await res.json().catch(() => null)) as { tickedAt?: number; players?: number } | null;
    return {
      at,
      status: res.status,
      sleptS: typeof answer?.tickedAt === 'number' ? Math.max(0, Math.round((at - answer.tickedAt) / 1000)) : null,
      players: answer?.players ?? null,
    };
  } catch {
    return { at, status: 0, sleptS: null, players: null };
  }
}
