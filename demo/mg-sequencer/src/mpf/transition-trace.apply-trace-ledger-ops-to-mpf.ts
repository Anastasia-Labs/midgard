import { transitionPhaseRank } from "@al-ft/midgard-fault-proofs/block-replay";
import * as SDK from "@al-ft/midgard-sdk/core";
import { Effect, Option } from "effect";

import {
  type NativeMpfGenerationHandle,
  type NativeMpfOwnerClient,
} from "../services/mpf-native-owner/index.js";
import { keyValuePhasRootWithCount } from "../workers/utils/mpf/phas.key-value-phas-non-membership-proof.js";
import { type MpfPathHydrationDiagnostics } from "./engine-config.js";
import { MpfError } from "./errors.js";
import { MidgardMpf } from "./store.js";
import {
  eventKeyFingerprint,
  type RetainedEventToStepMember,
  type RetainedTransitionTraceMember,
  type TransitionTraceSourceEvent,
} from "./trace-events.js";
import { type MpfBatchOp, type MpfInsertBatchOp } from "./types.js";

export type NativeMpfBuildContext = {
  readonly client: NativeMpfOwnerClient;
  readonly handle: NativeMpfGenerationHandle;
  readonly ownerBinarySha256: string;
  eventLog?: Buffer;
  eventLogDigest?: string;
  eventRoots?: readonly string[];
  candidateRoot?: string;
};

export type NativeMpfReplayBuild = {
  readonly schema: 1;
  readonly ownerBinarySha256: Buffer;
  readonly baseRoot: Buffer;
  readonly candidateRoot: Buffer;
  readonly eventLog: Buffer;
  readonly eventLogDigest: Buffer;
  readonly eventRoots: Buffer;
  readonly eventCount: number;
};

export type TransitionTraceBuildResult = {
  readonly finalUtxosRoot: string;
  readonly transitionTraceRoot: string;
  readonly eventToStepRoot: string;
  readonly transitionTraceMembers: readonly RetainedTransitionTraceMember[];
  readonly eventToStepMembers: readonly RetainedEventToStepMember[];
  readonly withdrawalCount: number;
  readonly forcedTransactionCount: number;
  readonly l2TransactionCount: number;
  readonly depositCount: number;
  readonly totalEventCount: number;
  readonly transitionStepCount: number;
  readonly pathHydration?: MpfPathHydrationDiagnostics;
  readonly nativePhaseMs?: {
    readonly validation: number;
    readonly eventLogEncode: number;
    readonly ownerApply: number;
    readonly ownerProofArena: number;
    readonly ownerMutation: number;
    readonly memberAssembly: number;
    readonly retainedRoots: number;
  };
};

export const countedRootFromEncodedEntries = (
  domain: SDK.RootDomain,
  entries: readonly { readonly key: Buffer; readonly value: Buffer }[],
  nativeClient?: NativeMpfOwnerClient,
): Effect.Effect<string, MpfError> =>
  Effect.gen(function* () {
    let phasRoot: string;
    let count: bigint;
    if (entries.length === 0) {
      phasRoot = SDK.EMPTY_MERKLE_TREE_ROOT;
      count = 0n;
    } else if (nativeClient?.buildScratchRoot !== undefined) {
      phasRoot = yield* Effect.tryPromise({
        try: () => nativeClient.buildScratchRoot!(entries),
        catch: (cause) => MpfError.rootBuild("native scratch root", cause),
      });
      count = BigInt(entries.length);
    } else {
      const phas = yield* keyValuePhasRootWithCount(
        entries.map((entry) => entry.key),
        entries.map((entry) => entry.value),
      );
      phasRoot = phas.root;
      count = phas.count;
    }
    return yield* SDK.commitCountedRootProgram({
      domain,
      phasRoot,
      count,
    }).pipe(
      Effect.mapError((cause) =>
        MpfError.rootBuild(
          "count-bound transition commitment",
          new Error("Failed to commit count-bound root", { cause }),
        ),
      ),
    );
  });

export const buildTransactionsSourceRoot = (
  entries: readonly MpfInsertBatchOp[],
  domain: SDK.RootDomain = SDK.ROOT_DOMAINS.transactionsV1,
  nativeClient?: NativeMpfOwnerClient,
): Effect.Effect<string, MpfError> =>
  countedRootFromEncodedEntries(domain, entries, nativeClient);

export const assertUniqueTransitionSourceEvents = (
  sourceEvents: readonly TransitionTraceSourceEvent[],
): Effect.Effect<void, MpfError> =>
  Effect.gen(function* () {
    const seen = new Set<string>();
    for (const [index, event] of sourceEvents.entries()) {
      const fingerprint = yield* eventKeyFingerprint(event.eventKey);
      if (seen.has(fingerprint)) {
        return yield* Effect.fail(
          MpfError.rootBuild(
            "transition trace",
            new Error(
              `Duplicate source event key at source index ${index.toString()}: ${fingerprint}`,
            ),
          ),
        );
      }
      seen.add(fingerprint);
    }
  });

export const assertCanonicalTransitionPhaseOrder = (
  sourceEvents: readonly TransitionTraceSourceEvent[],
): Effect.Effect<void, MpfError> =>
  Effect.gen(function* () {
    let lastRank = -1;
    for (const [index, sourceEvent] of sourceEvents.entries()) {
      const rank = transitionPhaseRank(sourceEvent.phase);
      if (rank < lastRank) {
        return yield* Effect.fail(
          MpfError.rootBuild(
            "transition trace",
            new Error(
              `Transition source events are not in canonical phase order at source index ${index.toString()}: phase=${sourceEvent.phase}`,
            ),
          ),
        );
      }
      lastRank = rank;
    }
  });

export const applyTraceLedgerOpsToMpf = (
  ledgerMpf: MidgardMpf,
  ops: readonly MpfBatchOp[],
  eventKeyDescription: string,
): Effect.Effect<void, MpfError> =>
  Effect.gen(function* () {
    if (ledgerMpf.usesStrictOverlayMutations()) {
      yield* ledgerMpf
        .applyBatch(ops)
        .pipe(
          Effect.mapError((cause) =>
            MpfError.rootBuild(
              "transition trace",
              new Error(
                `Transition event ${eventKeyDescription} failed strict ledger mutation`,
                { cause },
              ),
            ),
          ),
        );
      return;
    }
    const eventPresenceOverlay = new Map<string, boolean>();
    const isPresent = (key: Buffer): Effect.Effect<boolean, MpfError> => {
      const keyHex = key.toString("hex");
      const overlayPresence = eventPresenceOverlay.get(keyHex);
      if (overlayPresence !== undefined) {
        return Effect.succeed(overlayPresence);
      }
      return ledgerMpf.get(key).pipe(Effect.map(Option.isSome));
    };

    for (const op of ops) {
      const keyHex = op.key.toString("hex");
      const present = yield* isPresent(op.key);
      if (op.type === "delete") {
        if (!present) {
          return yield* Effect.fail(
            MpfError.rootBuild(
              "transition trace",
              new Error(
                `Transition event ${eventKeyDescription} deletes missing UTxO ${keyHex}`,
              ),
            ),
          );
        }
        eventPresenceOverlay.set(keyHex, false);
        continue;
      }
      if (present) {
        return yield* Effect.fail(
          MpfError.rootBuild(
            "transition trace",
            new Error(
              `Transition event ${eventKeyDescription} inserts duplicate UTxO ${keyHex}`,
            ),
          ),
        );
      }
      eventPresenceOverlay.set(keyHex, true);
    }

    yield* ledgerMpf.applyBatch(ops);
  });
