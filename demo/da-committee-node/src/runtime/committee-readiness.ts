import { DA_WANTED_HEADERS_MAX } from "@al-ft/midgard-core/da-blob";

import {
  type DaBondPoolCheck,
  daBondPoolReadinessReasons,
} from "../coordinator/pool-monitor.js";
import type { DaParamsVerdict } from "../l1/da-params-verdict.js";
import type { CommitteeL1Readiness } from "../l1/follower/l1-follower.js";
import type { MemberHealth } from "../member/health.js";

export const L1_STATE_QUEUE_UNHEALTHY = "l1_state_queue_unhealthy";
export const L1_DA_PARAMS_MISMATCH = "l1_da_params_mismatch";
export const L1_DA_PARAMS_UNAVAILABLE = "l1_da_params_unavailable";

/** The member stopped on a fault of its own; the process is exiting. */
export const COMMITTEE_MEMBER_FAILED = "committee_member_failed";

/** The landing comparison stopped because the wanted list is full. */
export const DA_WANTED_HEADERS_FULL = "da_wanted_headers_full";

/** The follower's state of the queue table: whether it holds a row the node
 * could not decode, or why that could not be read. */
export type QueueTableState =
  | Readonly<{ kind: "decoded" }>
  | Readonly<{ kind: "undecoded" }>
  | Readonly<{ kind: "unread"; reason: string }>;

/**
 * What a started member's readiness is decided from. Until the runtime has
 * started (the store's deployment initialized, the member started), `/readyz`
 * is the starting server's, not ready under `starting:<reason>`.
 */
export type CommitteeReadinessState = Readonly<{
  /** The follower's named reasons; empty when its source is healthy. */
  l1: readonly CommitteeL1Readiness[];
  queueTable: QueueTableState;
  /** Why the member stopped on a fault of its own, if it did. */
  memberFault: string | undefined;
  daParams: DaParamsVerdict;
  /** The last good bond pool read, if any. */
  bondPool: DaBondPoolCheck | undefined;
  /** The landing comparison stopped on a full wanted list. */
  wantedListFull: boolean;
}>;

/** One reason per condition the member is not ready on; empty when ready. */
export const committeeReadinessReasons = (
  state: CommitteeReadinessState,
): string[] => [
  ...state.l1.map(({ reason, detail }) => `${reason}: ${detail}`),
  ...(state.queueTable.kind === "decoded"
    ? []
    : state.queueTable.kind === "undecoded"
      ? [
          `${L1_STATE_QUEUE_UNHEALTHY}: invalid_output: the queue table holds a state queue output this node cannot decode`,
        ]
      : [`${L1_STATE_QUEUE_UNHEALTHY}: ${state.queueTable.reason}`]),
  ...(state.memberFault === undefined
    ? []
    : [`${COMMITTEE_MEMBER_FAILED}: ${state.memberFault}`]),
  ...(state.daParams.kind === "mismatch"
    ? [`${L1_DA_PARAMS_MISMATCH}: ${state.daParams.reason}`]
    : state.daParams.kind === "unread"
      ? [`${L1_DA_PARAMS_UNAVAILABLE}: ${state.daParams.reason}`]
      : []),
  ...(state.bondPool === undefined
    ? []
    : daBondPoolReadinessReasons(state.bondPool)),
  ...(state.wantedListFull
    ? [
        `${DA_WANTED_HEADERS_FULL}: the landing comparison stopped at ${DA_WANTED_HEADERS_MAX.toString()} wanted headers`,
      ]
    : []),
];

/** The member's health numbers, as `/healthz` carries them. */
export type MemberHealthJson = Readonly<{
  unheldHeaders: Readonly<{ count: number; comparisonStopped: boolean }>;
  /** Signer index to the header hash of its last attestation, hex. */
  lastAttestations: Readonly<Record<string, string>>;
  rejectedBlocks: Readonly<{ count: number; lastReason: string | null }>;
  /** ISO 8601; null until the member signs since it started. */
  lastSignedAt: string | null;
}>;

export const memberHealthJson = (health: MemberHealth): MemberHealthJson => ({
  unheldHeaders: { ...health.unheldHeaders },
  lastAttestations: Object.fromEntries(
    [...health.lastAttestations].map(([signerIndex, headerHash]) => [
      signerIndex.toString(),
      headerHash.toString("hex"),
    ]),
  ),
  rejectedBlocks: {
    count: health.rejectedBlocks.count,
    lastReason: health.rejectedBlocks.lastReason ?? null,
  },
  lastSignedAt: health.lastSignedAt?.toISOString() ?? null,
});
