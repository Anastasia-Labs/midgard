/** Amounts, times and hashes, as people read them. */

const LOVELACE_PER_ADA = 1_000_000n;
/** Exact ada text with grouped thousands: 1,250.5 */
export const formatAda = (lovelace: bigint): string => {
  const whole = (lovelace / LOVELACE_PER_ADA)
    .toString()
    .replace(/\B(?=(?:\d{3})+$)/gu, ",");
  const fraction = (lovelace % LOVELACE_PER_ADA)
    .toString()
    .padStart(6, "0")
    .replace(/0+$/u, "");
  return fraction === "" ? whole : `${whole}.${fraction}`;
};

export const shorten = (text: string, lead = 8, tail = 6): string =>
  text.length <= lead + tail + 1
    ? text
    : `${text.slice(0, lead)}…${text.slice(-tail)}`;

const UNITS = [
  ["day", 86_400_000],
  ["hour", 3_600_000],
  ["minute", 60_000],
] as const;

/** "7 days", "35 minutes", "2 hours"; under a minute, "less than a minute". */
export const formatDuration = (ms: number): string => {
  for (const [unit, size] of UNITS) {
    const count = Math.round(ms / size);
    if (ms >= size || (unit === "minute" && count === 1))
      return `${count.toString()} ${unit}${count === 1 ? "" : "s"}`;
  }
  return "less than a minute";
};

export const formatAgo = (then: number, now: number): string =>
  now - then < 45_000 ? "just now" : `${formatDuration(now - then)} ago`;

export const formatTime = (time: number): string =>
  new Intl.DateTimeFormat(undefined, {
    dateStyle: "medium",
    timeStyle: "short",
  }).format(time);
