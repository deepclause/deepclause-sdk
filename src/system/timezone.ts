/**
 * Host time-zone arithmetic for DML.
 *
 * The Prolog engine runs as WebAssembly without tzdata, so its
 * `stamp_date_time/3` accepts only `UTC` and explicit integer offsets. IANA
 * zones (and `Local`) are resolved here with the host's `Intl` database and
 * handed back as the integer offset the engine does understand. Nothing here
 * touches the filesystem, the network or a model.
 */
export interface ZoneResolution {
  /** The zone actually used; `Local` is replaced by the host zone name. */
  zone: string;
  /** Offset east of UTC in seconds at that instant (DST-correct). */
  offset: number;
}

const LOCAL = new Set(['local', 'host', 'system']);

/** Validate a zone name and resolve `Local` to the host's current zone. */
export function resolveTimeZone(zone: string): string {
  if (LOCAL.has(zone.toLowerCase())) return Intl.DateTimeFormat().resolvedOptions().timeZone || 'UTC';
  try {
    // Throws RangeError for unknown zones; also rejects empty/invalid text.
    new Intl.DateTimeFormat('en-US', { timeZone: zone });
  } catch {
    throw new Error(`Unknown time zone: ${zone}`);
  }
  return zone;
}

/** Offset east of UTC, in whole seconds, for one epoch timestamp in a zone. */
export function zoneOffsetSeconds(zone: unknown, stamp: unknown): ZoneResolution {
  const text = typeof zone === 'string' ? zone.trim() : '';
  if (!text) throw new Error('Supply an IANA time zone name, such as Asia/Shanghai, America/New_York or Local');
  if (typeof stamp !== 'number' || !Number.isFinite(stamp)) throw new Error('Supply a numeric epoch timestamp in seconds');
  const resolved = resolveTimeZone(text);
  if (resolved === 'UTC') return { zone: resolved, offset: 0 };
  const whole = Math.floor(stamp);
  const parts = new Intl.DateTimeFormat('en-US', {
    timeZone: resolved, hourCycle: 'h23',
    year: 'numeric', month: '2-digit', day: '2-digit',
    hour: '2-digit', minute: '2-digit', second: '2-digit',
  }).formatToParts(new Date(whole * 1000));
  const value = (type: Intl.DateTimeFormatPartTypes) => Number(parts.find(part => part.type === type)?.value);
  const wallClock = Date.UTC(value('year'), value('month') - 1, value('day'), value('hour') % 24, value('minute'), value('second'));
  if (!Number.isFinite(wallClock)) throw new Error(`Could not resolve time zone: ${resolved}`);
  return { zone: resolved, offset: Math.round((wallClock - whole * 1000) / 1000) };
}
