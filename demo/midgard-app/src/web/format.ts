/** Amounts, times and hashes, as people read them. */
import { UserError } from "./user-error.js";

const LOVELACE_PER_ADA = 1_000_000n;
/** More ada than will ever exist. */
const MAX_WHOLE_DIGITS = 11;

/** Reads a typed ada amount exactly; never through a floating point number. */
export const parseAda = (text: string): bigint => {
  const typed = text.trim();
  if (typed === "") throw new UserError("Enter an amount.");
  if (typed.includes(","))
    throw new UserError(
      "Use a dot for decimals and no commas, for example 1250.5",
    );
  const match = /^(\d*)(?:\.(\d*))?$/u.exec(typed);
  const [whole = "", fraction = ""] = match?.slice(1) ?? [];
  if (match === null || whole + fraction === "")
    throw new UserError("Enter a number, for example 25 or 12.5");
  if (fraction.length > 6)
    throw new UserError("Ada has at most 6 decimal places.");
  if (whole.replace(/^0+/u, "").length > MAX_WHOLE_DIGITS)
    throw new UserError("That is more ADA than exists.");
  const lovelace =
    BigInt(whole || "0") * LOVELACE_PER_ADA + BigInt(fraction.padEnd(6, "0"));
  if (lovelace === 0n)
    throw new UserError("Enter an amount greater than zero.");
  return lovelace;
};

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

/** The same amount as text `parseAda` reads back. */
export const editableAda = (lovelace: bigint): string =>
  formatAda(lovelace).replaceAll(",", "");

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
