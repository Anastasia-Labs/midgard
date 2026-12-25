import { CML } from "@lucid-evolution/lucid";

import {
  address,
  admitFraudProofRawL1Transaction,
  array,
  computeFraudProofRawL1RollbackCursor,
  outputAddress,
  point,
  utxo,
} from "./raw-l1-snapshot.admit-fraud-proof-raw-l1-transaction.js";
import {
  assetUnit,
  digest,
  exact,
  FRAUD_PROOF_RAW_L1_SNAPSHOT_SCHEMA_VERSION,
  type FraudProofL1ObservationDepth,
  type FraudProofRawL1ScopeRole,
  type FraudProofRawL1Snapshot,
  type FraudProofRawL1SnapshotRequest,
  type FraudProofRawL1Transaction,
  HEX_28,
  OUT_REF,
  RAW_L1_SCOPE_ROLES,
  string,
} from "./raw-l1-snapshot.compute-fraud-proof-raw-l1-snapshot-evidence-digest.js";
import {
  historyEntry,
  sameStringSet,
} from "./raw-l1-snapshot.history-entry.js";
import {
  unitBalancesOf,
  unitsHeldBy,
} from "./raw-l1-snapshot.units-touched.js";
import type { VerifiedFraudProofReleaseFinalityPolicy } from "./release-finality-policy.js";

/** The most out-refs one scope may name: a step reads a few, never a population. */
const MAX_SCOPE_OUT_REFS = 1_024;

const record = (
  value: unknown,
  label: string,
): Readonly<Record<string, unknown>> => {
  if (typeof value !== "object" || value === null || Array.isArray(value)) {
    throw new Error(`${label} must be a plain object`);
  }
  return value as Readonly<Record<string, unknown>>;
};

/** A scope's out-refs: exact, distinct, at least one and boundedly many. */
const scopeOutRefs = (value: unknown, label: string): readonly string[] => {
  if (
    !Array.isArray(value) ||
    value.length === 0 ||
    value.length > MAX_SCOPE_OUT_REFS
  ) {
    throw new Error(
      `${label} must name between 1 and ${MAX_SCOPE_OUT_REFS.toString()} out-refs`,
    );
  }
  for (const entry of value) {
    if (typeof entry !== "string" || !OUT_REF.test(entry)) {
      throw new Error(`${label} must hold exact out-refs`);
    }
  }
  if (new Set(value).size !== value.length) {
    throw new Error(`${label} names an out-ref twice`);
  }
  return Object.freeze([...(value as string[])]);
};

export const admitFraudProofRawL1Snapshot = ({
  value,
  request,
  releaseFinality,
  observationDepth = "release_finality",
  admitted,
}: {
  readonly value: unknown;
  readonly request: FraudProofRawL1SnapshotRequest;
  readonly releaseFinality: VerifiedFraudProofReleaseFinalityPolicy;
  readonly observationDepth?: FraudProofL1ObservationDepth;
  /** Transactions admitted before, by hash, whose exact bytes need no
   * decoding again (admitFraudProofRawL1Transaction). */
  readonly admitted?: ReadonlyMap<string, FraudProofRawL1Transaction>;
}): FraudProofRawL1Snapshot => {
  const minimumConfirmationDepth =
    observationDepth === "inclusion"
      ? 1
      : observationDepth === "recovery_finality"
        ? releaseFinality.policy.automaticRecoveryMaxDepth + 2
        : releaseFinality.policy.confirmationDepth;
  const root = exact(
    value,
    [
      "schemaVersion",
      "hubOraclePolicyId",
      "blueprintHash",
      "finalityPolicyDigest",
      "headerHash",
      "provenance",
      "cursor",
      "scopes",
      "historyUnits",
      "history",
      "transactions",
    ],
    "raw L1 snapshot",
  );
  if (root.schemaVersion !== FRAUD_PROOF_RAW_L1_SNAPSHOT_SCHEMA_VERSION) {
    throw new Error("raw L1 snapshot has an unsupported schema");
  }
  const hubOraclePolicyId = string(
    root.hubOraclePolicyId,
    "raw L1 snapshot hubOraclePolicyId",
  );
  const blueprintHash = digest(
    root.blueprintHash,
    "raw L1 snapshot blueprintHash",
  );
  const finalityPolicyDigest = digest(
    root.finalityPolicyDigest,
    "raw L1 snapshot finalityPolicyDigest",
  );
  const headerHash = string(root.headerHash, "raw L1 snapshot headerHash");
  if (!HEX_28.test(headerHash))
    throw new Error("raw L1 snapshot headerHash must be 28-byte hex");
  if (
    request.hubOraclePolicyId !== releaseFinality.hubOraclePolicyId ||
    request.blueprintHash !== releaseFinality.blueprintHash ||
    request.finalityPolicyDigest !== releaseFinality.policyDigest ||
    !HEX_28.test(request.headerHash)
  ) {
    throw new Error(
      "raw L1 request is not bound to the verified release identity",
    );
  }
  if (
    hubOraclePolicyId !== request.hubOraclePolicyId ||
    hubOraclePolicyId !== releaseFinality.hubOraclePolicyId ||
    blueprintHash !== request.blueprintHash ||
    blueprintHash !== releaseFinality.blueprintHash ||
    finalityPolicyDigest !== request.finalityPolicyDigest ||
    finalityPolicyDigest !== releaseFinality.policyDigest ||
    headerHash !== request.headerHash
  ) {
    throw new Error(
      "raw L1 snapshot changed a deployment/finality/header identity",
    );
  }
  const provenanceRecord = exact(
    root.provenance,
    [
      "trustClass",
      "sourceId",
      "grade",
      "sourceMode",
      "boundaryPoint",
      "tipPoint",
    ],
    "raw L1 snapshot provenance",
  );
  if (
    provenanceRecord.trustClass !== "authenticated_cardano_l1" ||
    provenanceRecord.grade !== "security" ||
    provenanceRecord.sourceMode !== "local_chain_follower"
  ) {
    throw new Error(
      "raw L1 snapshot lacks security-grade chain-follower provenance",
    );
  }
  const provenance = {
    trustClass: "authenticated_cardano_l1" as const,
    sourceId: string(provenanceRecord.sourceId, "raw L1 snapshot sourceId"),
    grade: "security" as const,
    sourceMode: "local_chain_follower" as const,
    boundaryPoint: point(
      provenanceRecord.boundaryPoint,
      "raw L1 boundary point",
    ),
    tipPoint: point(provenanceRecord.tipPoint, "raw L1 tip point"),
  };
  const cursorRecord = exact(
    root.cursor,
    ["point", "tip", "confirmationDepth", "rollbackCursor"],
    "raw L1 snapshot cursor",
  );
  if (
    !Number.isSafeInteger(cursorRecord.confirmationDepth) ||
    (cursorRecord.confirmationDepth as number) < minimumConfirmationDepth
  ) {
    throw new Error(
      "raw L1 snapshot cursor is below the required observation depth",
    );
  }
  const cursor = {
    point: point(cursorRecord.point, "raw L1 cursor point"),
    tip: point(cursorRecord.tip, "raw L1 cursor tip"),
    confirmationDepth: cursorRecord.confirmationDepth as number,
    rollbackCursor: digest(
      cursorRecord.rollbackCursor,
      "raw L1 rollback cursor",
    ),
  };
  if (
    provenance.boundaryPoint.pointId !== cursor.point.pointId ||
    provenance.tipPoint.pointId !== cursor.tip.pointId
  ) {
    throw new Error(
      "raw L1 provider checkpoints disagree with the rollback cursor",
    );
  }
  const expectedCursorDepth =
    BigInt(cursor.tip.blockNo) - BigInt(cursor.point.blockNo) + 1n;
  if (
    expectedCursorDepth <= 0n ||
    expectedCursorDepth !== BigInt(cursor.confirmationDepth) ||
    BigInt(cursor.point.slot) > BigInt(cursor.tip.slot)
  ) {
    throw new Error(
      "raw L1 cursor confirmation depth disagrees with chain points",
    );
  }
  if (
    cursor.rollbackCursor !==
    computeFraudProofRawL1RollbackCursor({
      hubOraclePolicyId,
      blueprintHash,
      finalityPolicyDigest,
      sourceId: provenance.sourceId,
      pointId: cursor.point.pointId,
    })
  ) {
    throw new Error(
      "raw L1 rollback cursor does not bind the release and chain point",
    );
  }
  const requestedScopes = new Map(
    request.scopes.map((scope, index) => {
      const label = `raw L1 request scopes[${index.toString()}]`;
      if (!RAW_L1_SCOPE_ROLES.has(scope.role)) {
        throw new Error(`${label}.role is unsupported`);
      }
      return [
        scope.role,
        {
          address: address(scope.address, `${label}.address`),
          outRefs:
            scope.outRefs === undefined
              ? undefined
              : scopeOutRefs(scope.outRefs, `${label}.outRefs`),
        },
      ] as const;
    }),
  );
  if (requestedScopes.size !== request.scopes.length) {
    throw new Error("raw L1 request contains duplicate scope roles");
  }
  const seenRoles = new Set<string>();
  const scopes = array(root.scopes, "raw L1 snapshot scopes").map(
    (candidate, index) => {
      const label = `raw L1 snapshot scopes[${index.toString()}]`;
      const requested = requestedScopes.get(
        record(candidate, label).role as FraudProofRawL1ScopeRole,
      );
      const parsed = exact(
        candidate,
        requested?.outRefs === undefined
          ? ["role", "address", "utxos"]
          : ["role", "address", "outRefs", "utxos"],
        label,
      );
      const role = string(
        parsed.role,
        `${label}.role`,
      ) as FraudProofRawL1ScopeRole;
      const scopedAddress = address(parsed.address, `${label}.address`);
      if (
        !RAW_L1_SCOPE_ROLES.has(role) ||
        seenRoles.has(role) ||
        requested?.address !== scopedAddress
      ) {
        throw new Error(`${label} is duplicate or was not exactly requested`);
      }
      seenRoles.add(role);
      const outRefs =
        requested.outRefs === undefined
          ? undefined
          : scopeOutRefs(parsed.outRefs, `${label}.outRefs`);
      if (
        outRefs !== undefined &&
        (outRefs.length !== requested.outRefs!.length ||
          outRefs.some((outRef, at) => outRef !== requested.outRefs![at]))
      ) {
        throw new Error(`${label}.outRefs are not the requested out-refs`);
      }
      const utxos = array(parsed.utxos, `${label}.utxos`).map(
        (entry, utxoIndex) =>
          utxo(entry, `${label}.utxos[${utxoIndex.toString()}]`),
      );
      if (new Set(utxos.map((entry) => entry.outRef)).size !== utxos.length) {
        throw new Error(`${label} contains duplicate outRefs`);
      }
      if (
        outRefs !== undefined &&
        utxos.some((entry) => !outRefs.includes(entry.outRef))
      ) {
        throw new Error(`${label} contains an output it was not scoped to`);
      }
      if (utxos.some((entry) => outputAddress(entry) !== scopedAddress)) {
        throw new Error(`${label} contains an output from a different address`);
      }
      return outRefs === undefined
        ? { role, address: scopedAddress, utxos }
        : { role, address: scopedAddress, outRefs, utxos };
    },
  );
  if (seenRoles.size !== requestedScopes.size) {
    throw new Error("raw L1 snapshot omitted an address scope");
  }
  const historyUnits = array(
    root.historyUnits,
    "raw L1 snapshot historyUnits",
  ).map((unit, index) =>
    assetUnit(unit, `raw L1 snapshot historyUnits[${index.toString()}]`),
  );
  const requestedHistoryUnits = request.historyUnits.map((unit, index) =>
    assetUnit(unit, `raw L1 request historyUnits[${index.toString()}]`),
  );
  if (
    new Set(requestedHistoryUnits).size !== requestedHistoryUnits.length ||
    new Set(historyUnits).size !== historyUnits.length ||
    !sameStringSet(historyUnits, requestedHistoryUnits)
  ) {
    throw new Error("raw L1 snapshot changed the requested history units");
  }
  const transactions = array(
    root.transactions,
    "raw L1 snapshot transactions",
  ).map((candidate, index) =>
    admitFraudProofRawL1Transaction(
      candidate,
      `raw L1 snapshot transactions[${index.toString()}]`,
      minimumConfirmationDepth,
      admitted,
    ),
  );
  if (
    new Set(transactions.map((entry) => entry.txHash)).size !==
    transactions.length
  ) {
    throw new Error("raw L1 snapshot contains duplicate transactions");
  }
  const transactionHashes = new Set(transactions.map((entry) => entry.txHash));
  const transactionByHash = new Map(
    transactions.map((entry) => [entry.txHash, entry] as const),
  );
  for (const [index, entry] of transactions.entries()) {
    const expectedDepth =
      BigInt(cursor.tip.blockNo) - BigInt(entry.inclusionPoint.blockNo) + 1n;
    if (
      expectedDepth <= 0n ||
      expectedDepth !== BigInt(entry.confirmationDepth) ||
      BigInt(entry.inclusionPoint.blockNo) > BigInt(cursor.point.blockNo) ||
      BigInt(entry.inclusionPoint.slot) > BigInt(cursor.point.slot)
    ) {
      throw new Error(
        `raw L1 snapshot transactions[${index.toString()}] has inconsistent inclusion finality`,
      );
    }
  }
  const history = array(root.history, "raw L1 snapshot history").map(
    (candidate, index) =>
      historyEntry(candidate, `raw L1 snapshot history[${index.toString()}]`),
  );
  if (
    new Set(history.map((entry) => entry.unit)).size !== history.length ||
    !sameStringSet(
      history.map((entry) => entry.unit),
      requestedHistoryUnits,
    )
  ) {
    throw new Error(
      "raw L1 snapshot omitted or duplicated unit history coverage",
    );
  }
  const balances = transactions.map(unitBalancesOf);
  const held = scopes.map((scope) =>
    scope.utxos.map((candidate) => {
      const units = unitsHeldBy(candidate.outputCbor);
      return historyUnits.some((unit) => units.has(unit));
    }),
  );
  for (const [index, entry] of history.entries()) {
    const actualHashes = transactions
      .filter((_candidate, position) => balances[position]!.has(entry.unit))
      .map((candidate) => candidate.txHash);
    if (
      entry.completeThroughPointId !== cursor.point.pointId ||
      entry.transactionHashes.some(
        (txHash) => !transactionHashes.has(txHash),
      ) ||
      !sameStringSet(entry.transactionHashes, actualHashes)
    ) {
      throw new Error(
        `raw L1 snapshot history[${index.toString()}] is incomplete or references a transaction that does not touch its unit`,
      );
    }
    // An input may be left unresolved only when it holds none of the
    // history's unit: a missed spend would read as a unit still standing.
    const unbalanced = balances.findIndex(
      (balance) => (balance.get(entry.unit) ?? 0n) !== 0n,
    );
    if (unbalanced >= 0) {
      throw new Error(
        `raw L1 snapshot transactions[${unbalanced.toString()}] leaves an input holding ${entry.unit} unresolved`,
      );
    }
  }
  for (const [scopeIndex, scope] of scopes.entries()) {
    for (const [utxoIndex, candidate] of scope.utxos.entries()) {
      if (!held[scopeIndex]![utxoIndex]) continue;
      const match = OUT_REF.exec(candidate.outRef);
      const creation =
        match === null ? undefined : transactionByHash.get(match[1]!);
      const outputIndex = match === null ? -1 : Number(match[2]);
      const createdOutputs =
        creation?.bodyCbor === undefined
          ? undefined
          : CML.TransactionBody.from_cbor_hex(creation.bodyCbor).outputs();
      const createdOutput =
        createdOutputs === undefined || outputIndex >= createdOutputs.len()
          ? undefined
          : createdOutputs.get(outputIndex);
      if (
        createdOutput === undefined ||
        createdOutput.to_canonical_cbor_hex() !== candidate.outputCbor
      ) {
        throw new Error(
          `raw L1 snapshot scopes[${scopeIndex.toString()}].utxos[${utxoIndex.toString()}] lacks its exact admitted creation transaction`,
        );
      }
    }
  }
  return {
    schemaVersion: FRAUD_PROOF_RAW_L1_SNAPSHOT_SCHEMA_VERSION,
    hubOraclePolicyId,
    blueprintHash,
    finalityPolicyDigest,
    headerHash,
    provenance,
    cursor,
    scopes,
    historyUnits,
    history,
    transactions,
  };
};
