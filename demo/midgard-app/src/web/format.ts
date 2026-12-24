/** Times and hashes, as people read them. */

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
