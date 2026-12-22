/** How far a transfer got, told in stages that each really happened. */
import { type Observation } from "./activity.js";
import { formatDuration, formatTime } from "./format.js";
import { type HeadLevel, type Timing } from "./node-api.js";

type Payment = {
  readonly kind: "send" | "receipt" | "prepared-withdrawal";
  readonly at: number;
};
type Move = {
  readonly kind: "deposit" | "withdrawal";
  readonly inclusionTime: number;
  readonly expiresAt?: number;
};
/** What telling an item's progress takes, whoever knows of it. */
type Tracked = (Payment | Move) & { readonly failed?: string };

export type Stage = {
  readonly name: string;
  readonly state: "done" | "current" | "ahead" | "failed";
  readonly detail?: string;
};

export type Progress = {
  readonly headline: string;
  readonly stages: readonly Stage[];
  /** Set when nothing more will happen. */
  readonly outcome?: "done" | "failed";
};

/** Cardano's own delay, and the indexers' behind it, before an absence counts. */
const ARRIVAL_GRACE_MS = 10 * 60_000;
/** A node normally lists a send within a second. */
export const SEND_LISTED_MS = 60_000;

/** When the safety wait of a block written to Cardano at this time ends. */
export const finalAt = (
  blockTime: string | null | undefined,
  timing: Timing | undefined,
): number | undefined =>
  typeof blockTime === "string" && timing !== undefined
    ? Date.parse(blockTime) + timing.blockMaturityMs
    : undefined;

const isFinal = (level: HeadLevel | undefined): boolean =>
  level === "merged" || level === "final";
const isWritten = (level: HeadLevel | undefined): boolean =>
  level !== undefined && level !== "soft";

/** Stages in order; those before `current` are done. */
const stagesAt = (
  names: readonly (readonly [name: string, detail?: string])[],
  current: number,
): readonly Stage[] =>
  names.map(([name, detail], index) => ({
    name,
    detail,
    state: index < current ? "done" : index === current ? "current" : "ahead",
  }));

const failedAt = (names: readonly string[], failure: string): Progress => ({
  headline: failure,
  stages: [
    ...names.map((name) => ({ name, state: "done" as const })),
    { name: failure, state: "failed" },
  ],
  outcome: "failed",
});

const sendProgress = (
  item: Payment,
  observation: Observation | undefined,
  now: number,
  timing: Timing | undefined,
): Progress => {
  const status =
    observation?.kind === "transaction" ? observation.status : undefined;
  if (status?.status === "rejected")
    return failedAt(["Sent"], "Refused, your funds did not move");
  const final = finalAt(status?.blockTime, timing);
  const names = [
    ["Accepted by Midgard", "Spendable right away"],
    ["Written to Cardano", "With the next block"],
    [
      "Final",
      final !== undefined
        ? `From about ${formatTime(final)}, nobody can dispute it`
        : timing === undefined
          ? undefined
          : `${formatDuration(timing.blockMaturityMs)} after that, nobody can dispute it`,
    ],
  ] as const;
  const level = status?.headLevel;
  if (isFinal(level))
    return {
      headline: "Final",
      stages: stagesAt(names, names.length),
      outcome: "done",
    };
  if (isWritten(level))
    return { headline: "Written to Cardano", stages: stagesAt(names, 2) };
  if (status?.status === "accepted" || status?.status === "committed")
    return { headline: "Accepted", stages: stagesAt(names, 1) };
  // Never a failure: a signed payment has no end date, so it can still count.
  return observation !== undefined && now - item.at > SEND_LISTED_MS
    ? {
        headline: "Not confirmed yet",
        stages: [
          {
            name: "Waiting for Midgard to confirm it",
            state: "current",
            detail:
              "Your balance shows what you still hold. Do not send it a second time while this shows.",
          },
          ...stagesAt(names, 0)
            .slice(1)
            .map((stage) => ({ ...stage, state: "ahead" as const })),
        ],
      }
    : { headline: "Sending", stages: stagesAt(names, 0) };
};

const neverArrived = ({ expiresAt }: Move, now: number): boolean =>
  expiresAt !== undefined && now > expiresAt + ARRIVAL_GRACE_MS;

const depositProgress = (
  item: Move,
  observation: Observation | undefined,
  now: number,
): Progress => {
  const status =
    observation?.kind === "deposit" ? observation.status : undefined;
  const wait = Math.max(0, item.inclusionTime - now);
  const names = [
    ["Sent to Cardano", "Usually within a minute or two"],
    [
      "Waiting its turn",
      wait > 0
        ? `Ready for a Midgard block in about ${formatDuration(wait)}`
        : "Ready; the next Midgard block takes it",
    ],
    ["On Midgard"],
  ] as const;
  if (status === undefined) {
    if (observation !== undefined && neverArrived(item, now))
      return failedAt(
        ["Signed"],
        "Never reached Cardano, nothing left your wallet",
      );
    return { headline: "On its way to Cardano", stages: stagesAt(names, 0) };
  }
  if (status.status === "awaiting")
    return {
      headline:
        wait > 0
          ? `Arrives in about ${formatDuration(wait)}`
          : "Arrives with the next block",
      stages: stagesAt(names, 1),
    };
  return {
    headline: "Arrived",
    stages: stagesAt(names, names.length),
    outcome: "done",
  };
};

const withdrawalProgress = (
  item: Move,
  observation: Observation | undefined,
  now: number,
  timing: Timing | undefined,
): Progress => {
  const status =
    observation?.kind === "withdrawal" ? observation.status : undefined;
  // The wait starts with the block that takes it, which cannot be before this.
  const payable =
    finalAt(status?.blockTime, timing) ??
    (timing === undefined
      ? undefined
      : item.inclusionTime + timing.blockMaturityMs);
  const names = [
    ["Requested on Cardano", "Usually within a minute or two"],
    ["Taken into a Midgard block", `After ${formatTime(item.inclusionTime)}`],
    [
      timing === undefined
        ? "Safety wait"
        : `Safety wait of ${formatDuration(timing.blockMaturityMs)}`,
      payable === undefined ? undefined : `Until about ${formatTime(payable)}`,
    ],
    ["Paid out on Cardano", "Automatically"],
  ] as const;
  if (status === undefined) {
    if (observation !== undefined && neverArrived(item, now))
      return failedAt(
        ["Signed"],
        "Never reached Cardano, your funds are still on Midgard",
      );
    return { headline: "On its way to Cardano", stages: stagesAt(names, 0) };
  }
  if (status.status === "settled")
    return {
      headline: "Paid out",
      stages: stagesAt(names, names.length),
      outcome: "done",
    };
  if (
    status.status === "refunded" ||
    (status.validity !== null && status.validity !== "WithdrawalIsValid")
  )
    return failedAt(
      ["Requested on Cardano"],
      "Could not be paid out, nothing was taken from Midgard",
    );
  if (status.status === "awaiting")
    return {
      headline: "Waiting for a Midgard block",
      stages: stagesAt(names, 1),
    };
  return payable === undefined || payable > now
    ? {
        headline:
          payable === undefined
            ? "Paid out after the safety wait"
            : `Paid out in about ${formatDuration(payable - now)}`,
        stages: stagesAt(names, 2),
      }
    : { headline: "Being paid out", stages: stagesAt(names, 3) };
};

export const progressOf = (
  item: Tracked,
  observation: Observation | undefined,
  now: number,
  timing: Timing | undefined,
): Progress => {
  if (item.failed !== undefined)
    return { headline: item.failed, stages: [], outcome: "failed" };
  switch (item.kind) {
    case "send":
    case "receipt":
    case "prepared-withdrawal":
      return sendProgress(item, observation, now, timing);
    case "deposit":
      return depositProgress(item, observation, now);
    case "withdrawal":
      return withdrawalProgress(item, observation, now, timing);
  }
};
