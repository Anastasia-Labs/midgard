/**
 * What the defending operator's fiber plays against: its own Lucid, with
 * the operator wallet and its pocket selected (`selectNodeWallet`), the
 * dispute's contracts, the published references its moves read, and the
 * L1 outputs every Defend reads (our active-operator node, the case
 * configuration and the hub oracle), read from the follower's facts by
 * their tokens, never from a provider or from a predicted output.
 */
import type { L1SlotConfig } from "@al-ft/midgard-core/l1-slot-config";
import { compareOutRefs } from "@al-ft/midgard-core/out-ref";
import {
  liveUtxosIn,
  outputsIn,
  postgresDialect,
} from "@al-ft/midgard-l1-follower";
import { toLucidUtxo } from "@al-ft/midgard-l1-follower/provider";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import type * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import {
  isSameScriptRef,
  referenceScriptAuthTokenName,
  referenceScriptAuthUnit,
} from "@al-ft/midgard-sdk/state-queue";
import { SqlClient } from "@effect/sql";
import {
  getAddressDetails,
  type LucidEvolution,
  type Network,
  type Script,
  type UTxO,
  validatorToScriptHash,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { followerSqlTx } from "../database/follower-schema.js";
import {
  VALIDATION_TRACE_AWARD_ROLE,
  type ValidationTraceExpirableThread,
  validationTraceResolutionHolders,
} from "./holders.js";
import type { DefenseLedgers, DefenseMaterialWorker } from "./material.js";
import { type DefenseMaterialCache, DefenseSurveyFailed } from "./survey.js";

export type ValidationTraceDisputeContracts =
  SDKFraudProof.ValidationTraceDisputeFaultProofContracts["validationTraceDispute"];

/** The published reference scripts the defender's transactions read. */
export type ValidationTraceDefenseReferences = Readonly<{
  case: UTxO;
  game: UTxO;
  timeout: UTxO;
  boundary: UTxO;
  threadExpiry: UTxO;
}>;

export type ValidationTraceDefensePort = Readonly<{
  /** The defender's own Lucid: the operator wallet, with its pocket. */
  lucid: LucidEvolution;
  network: Network;
  dispute: ValidationTraceDisputeContracts;
  activeOperatorsPolicyId: string;
  hubOraclePolicyId: string;
  /** The state queue's policy: material reads a block's header from its
   * node. */
  stateQueuePolicyId: string;
  protocolParamsPolicyId: string;
  /** Our operator key hash. */
  ourVkh: string;
  /** The operator wallet's Base address. */
  baseAddress: string;
  /** The operator key's Enterprise address: the defense pocket. */
  pocketAddress: string;
  l1SlotConfig: L1SlotConfig;
  /** Resolves the published references; they are read once a move needs them. */
  references: Effect.Effect<ValidationTraceDefenseReferences, Error>;
  /** Optional pre-resolved reference scripts for `award` and one-step
   * `resolution` holders, keyed by lowercase spending script hash. */
  holderReferences?: Readonly<Record<string, UTxO>> | undefined;
  /** Optional resolver for an `award` or `resolution` holder's published
   * reference script when not pre-populated in `holderReferences`. */
  resolveHolderReference?:
    | ((
        input: Readonly<{
          at: "award" | "resolution";
          scriptHash: string;
          role?: string | undefined;
        }>,
      ) => Effect.Effect<UTxO | undefined, Error>)
    | undefined;
  /** The state-queue mutation lease a Defend holds. */
  lease: Readonly<{ ttlMs: number; renewIntervalMs: number }>;
  /** The fiber's tick: the bound past a move's validity a hold waits. */
  tickMs: number;
  /** How often a held Defend looks for its landing. */
  pollMs: number;
  /** Deterministic defense material by case, kept across ticks. */
  cache: DefenseMaterialCache;
  /** The ledgers the node's store retains, which material is built on. */
  ledgers: DefenseLedgers;
  /** The worker defense material is built in; the node's own by default. */
  materialWorker?: DefenseMaterialWorker | undefined;
}>;

/** The outputs a Defend reads beside the case; undefined when absent. */
export type ValidationTraceDefenseAnchors = Readonly<{
  activeNode: UTxO | undefined;
  caseConfig: UTxO | undefined;
  hubOracle: UTxO | undefined;
}>;

/** The live output holding `unit`, when exactly one does. */
const liveByUnitIn = async (
  tx: Parameters<typeof liveUtxosIn>[0],
  unit: string,
): Promise<UTxO | undefined> => {
  const read = await liveUtxosIn(tx, postgresDialect, {
    by: "unit",
    policyId: Buffer.from(unit.slice(0, 56), "hex"),
    assetName: Buffer.from(unit.slice(56), "hex"),
  });
  if (read.kind !== "ok")
    throw new Error(`the follower cannot read live outputs: ${read.kind}`);
  const [only, ...rest] = read.utxos;
  return only === undefined || rest.length > 0
    ? undefined
    : toLucidUtxo(only.outRef, only.output);
};

/** The units a defense reads, beside a case's own. */
export const defenseAnchorUnits = (port: ValidationTraceDefensePort) => ({
  activeNode:
    port.activeOperatorsPolicyId +
    SDK.ACTIVE_OPERATOR_NODE_ASSET_NAME_PREFIX +
    port.ourVkh,
  caseConfig:
    port.dispute.caseConfig.policyId + SDKDa.VALIDATION_CASE_CONFIG_ASSET_NAME,
  hubOracle: port.hubOraclePolicyId + SDK.HUB_ORACLE_ASSET_NAME,
});

/**
 * The live outputs holding `units`, in one follower snapshot, by key;
 * each is undefined when no single live output holds it.
 */
export const readLiveByUnits = <K extends string>(
  units: Readonly<Record<K, string>>,
): Effect.Effect<
  Readonly<Record<K, UTxO | undefined>>,
  DefenseSurveyFailed,
  SqlClient.SqlClient
> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    return yield* sql.withTransaction(
      Effect.flatMap(followerSqlTx, (tx) =>
        Effect.tryPromise(async () => {
          const found = {} as Record<K, UTxO | undefined>;
          for (const key of Object.keys(units) as K[])
            found[key] = await liveByUnitIn(tx, units[key]);
          return found;
        }),
      ),
    );
  }).pipe(
    Effect.mapError(
      (cause) =>
        new DefenseSurveyFailed({
          message: "the defense's live outputs could not be read",
          cause,
        }),
    ),
  );

/** Our active node, the case configuration and the hub oracle, now. */
export const readDefenseAnchors = (
  port: ValidationTraceDefensePort,
): Effect.Effect<
  ValidationTraceDefenseAnchors,
  DefenseSurveyFailed,
  SqlClient.SqlClient
> => readLiveByUnits(defenseAnchorUnits(port));

/**
 * The live outputs at the operator wallet and the pocket in one follower
 * snapshot, whatever our live intents hold and with none of their
 * predicted change: the wallets as they are once those intents die.
 */
export const readWalletFacts = (
  port: Pick<ValidationTraceDefensePort, "baseAddress" | "pocketAddress">,
): Effect.Effect<
  Readonly<{ base: readonly UTxO[]; pocket: readonly UTxO[] }>,
  DefenseSurveyFailed,
  SqlClient.SqlClient
> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    return yield* sql.withTransaction(
      Effect.flatMap(followerSqlTx, (tx) =>
        Effect.tryPromise(async () => {
          const at = async (address: string) => {
            const read = await liveUtxosIn(tx, postgresDialect, {
              by: "address",
              address: Buffer.from(
                getAddressDetails(address).address.hex,
                "hex",
              ),
            });
            if (read.kind !== "ok")
              throw new Error(
                `the follower cannot read live outputs: ${read.kind}`,
              );
            return read.utxos.map(({ outRef, output }) =>
              toLucidUtxo(outRef, output),
            );
          };
          return {
            base: await at(port.baseAddress),
            pocket: await at(port.pocketAddress),
          };
        }),
      ),
    );
  }).pipe(
    Effect.mapError(
      (cause) =>
        new DefenseSurveyFailed({
          message: "the defense wallets' live outputs could not be read",
          cause,
        }),
    ),
  );

const CASE_ROLE_TOKEN_HEX = referenceScriptAuthTokenName(
  "V1 validation-trace case",
);

/** Infers the reference-script auth policy id from `references.case`, when present. */
const authPolicyFromCaseReference = (caseRef: UTxO): string | undefined => {
  for (const [unit, qty] of Object.entries(caseRef.assets)) {
    if (unit === "lovelace" || qty !== 1n || unit.length <= 56) continue;
    if (unit.slice(56) === CASE_ROLE_TOKEN_HEX) return unit.slice(0, 56);
  }
  return undefined;
};

const matchesHolderScript = (
  utxo: UTxO,
  scriptHash: string,
  expectedScript: Script | undefined,
): boolean => {
  const { scriptRef } = utxo;
  if (scriptRef == null) return false;
  if (expectedScript !== undefined)
    return isSameScriptRef(scriptRef, expectedScript);
  try {
    return validatorToScriptHash(scriptRef).toLowerCase() === scriptHash;
  } catch {
    return false;
  }
};

const pickHolderReference = (
  candidates: readonly UTxO[],
  input: Readonly<{
    scriptHash: string;
    expectedScript: Script | undefined;
    preferredAddress: string;
    authRoleUnit: string | undefined;
  }>,
): UTxO | undefined => {
  const matching = candidates
    .filter((utxo) =>
      matchesHolderScript(utxo, input.scriptHash, input.expectedScript),
    )
    .sort(compareOutRefs);
  if (matching.length === 0) return undefined;
  if (input.authRoleUnit !== undefined) {
    const authenticated = matching.find(
      (utxo) =>
        utxo.address === input.preferredAddress &&
        utxo.assets[input.authRoleUnit!] === 1n,
    );
    if (authenticated !== undefined) return authenticated;
  }
  return (
    matching.find((utxo) => utxo.address === input.preferredAddress) ??
    matching[0]
  );
};

/**
 * Looks up live tracked outputs carrying `scriptHash` via the follower DB's
 * `l1_outputs_script_ref` partial index (O(1) rows read).
 */
const readReferenceScriptsByHash = (
  scriptHash: string,
  preferredAddress: string,
): Effect.Effect<readonly UTxO[], Error, SqlClient.SqlClient> =>
  Effect.gen(function* () {
    const sql = yield* SqlClient.SqlClient;
    return yield* sql.withTransaction(
      Effect.flatMap(followerSqlTx, (tx) =>
        Effect.tryPromise(async () => {
          const hashBuf = Buffer.from(scriptHash, "hex");
          const addrBuf = Buffer.from(
            getAddressDetails(preferredAddress).address.hex,
            "hex",
          );
          const rows = await tx.query(
            `SELECT tx_hash, output_index FROM l1_outputs
             WHERE script_ref_hash = ? AND spent_slot IS NULL
             ORDER BY CASE WHEN address = ? THEN 0 ELSE 1 END, tx_hash, output_index
             LIMIT 32`,
            [hashBuf, addrBuf],
          );
          if (rows.length === 0) return [] as UTxO[];
          const outRefs = rows.map((row) => ({
            txHash: Buffer.from(row.tx_hash as Uint8Array),
            index: Number(row.output_index),
          }));
          const stored = await outputsIn(tx, postgresDialect, outRefs);
          return stored.flatMap((entry) =>
            entry !== null &&
            entry.spent === null &&
            entry.output.scriptRef !== null
              ? [toLucidUtxo(entry.outRef, entry.output)]
              : [],
          );
        }),
      ),
    );
  }).pipe(
    Effect.mapError(
      (cause) =>
        new Error(
          `validation-trace defense: could not read reference script ${scriptHash}`,
          { cause },
        ),
    ),
  );

/**
 * Resolves the published reference script UTxO for `thread`'s holder (`game`,
 * `timeout`, `boundary`, `award`, or any of the one-step `resolution`
 * holders), checking pre-resolved `references`, optional `port` override,
 * the follower's indexed `l1_outputs_script_ref` table, and Lucid's reference
 * script address fallback.
 */
export const resolveExpiryHolderReference = (
  port: ValidationTraceDefensePort,
  references: ValidationTraceDefenseReferences,
  thread: ValidationTraceExpirableThread,
): Effect.Effect<UTxO, Error, SqlClient.SqlClient> =>
  Effect.gen(function* () {
    if (
      thread.at === "game" ||
      thread.at === "timeout" ||
      thread.at === "boundary"
    )
      return references[thread.at];
    const at = thread.at;
    const scriptHash = (
      at === "award"
        ? thread.holderScriptHash || port.dispute.award.spendingScriptHash
        : thread.holderScriptHash
    ).toLowerCase();
    if (scriptHash.length !== 56)
      return yield* Effect.fail(
        new Error(
          `validation-trace defense: ${at} expiry thread ${thread.unit} has no holder script hash`,
        ),
      );
    const catalogEntry =
      at === "resolution"
        ? validationTraceResolutionHolders(port.dispute).get(scriptHash)
        : undefined;
    const holderRole =
      thread.holderRole ??
      (at === "award" ? VALIDATION_TRACE_AWARD_ROLE : catalogEntry?.role);
    const expectedScript =
      at === "award" ? port.dispute.award.spendingScript : catalogEntry?.script;

    const preResolved = port.holderReferences?.[scriptHash];
    if (
      preResolved !== undefined &&
      matchesHolderScript(preResolved, scriptHash, expectedScript)
    )
      return preResolved;

    if (port.resolveHolderReference !== undefined) {
      const fromPort = yield* port.resolveHolderReference({
        at,
        scriptHash,
        role: holderRole,
      });
      if (
        fromPort !== undefined &&
        matchesHolderScript(fromPort, scriptHash, expectedScript)
      )
        return fromPort;
    }

    const preferredAddress = references.case.address;
    const authPolicyId = authPolicyFromCaseReference(references.case);
    let authRoleUnit: string | undefined;
    if (authPolicyId !== undefined && holderRole !== undefined) {
      try {
        authRoleUnit = referenceScriptAuthUnit(authPolicyId, holderRole);
      } catch {
        authRoleUnit = undefined;
      }
    }
    const criteria = {
      scriptHash,
      expectedScript,
      preferredAddress,
      authRoleUnit,
    };

    const fromFollower = pickHolderReference(
      yield* readReferenceScriptsByHash(scriptHash, preferredAddress),
      criteria,
    );
    if (fromFollower !== undefined) return fromFollower;

    if (authRoleUnit !== undefined) {
      const byRole = yield* Effect.tryPromise(() =>
        port.lucid.utxosAtWithUnit(preferredAddress, authRoleUnit),
      ).pipe(Effect.catchAll(() => Effect.succeed([] as UTxO[])));
      const foundByRole = pickHolderReference(byRole, criteria);
      if (foundByRole !== undefined) return foundByRole;
    }

    const fallbackAddresses = [
      ...new Set([
        references.case.address,
        references.boundary.address,
        references.threadExpiry.address,
      ]),
    ];
    for (const address of fallbackAddresses) {
      const atAddress = yield* Effect.tryPromise(() =>
        port.lucid.utxosAt(address),
      ).pipe(Effect.catchAll(() => Effect.succeed([] as UTxO[])));
      const found = pickHolderReference(atAddress, criteria);
      if (found !== undefined) return found;
    }

    return yield* Effect.fail(
      new Error(
        `validation-trace defense: missing published reference script for ${at} holder ${holderRole ?? scriptHash}`,
      ),
    );
  });
