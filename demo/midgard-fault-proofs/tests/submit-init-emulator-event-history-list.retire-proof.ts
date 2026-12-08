import { aikenSerialisedPlutusDataCborPreservingMapOrder } from "@al-ft/midgard-core/plutus-data-cbor";
import {
  commitCountedRootProgram,
  DepositInfo,
  OutputReference,
  Proof,
  WithdrawalInfo,
} from "@al-ft/midgard-sdk/core";
import type { EventHistoryPayload } from "@al-ft/midgard-sdk/users";
import { Data, type UTxO } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  buildCountedRoot,
  keyValuePhasProof,
} from "../src/transition-trace/phas.js";
import { syntheticDeepMembershipProof } from "./support/synthetic-deep-proof.js";

export const outRefKey = (u: Pick<UTxO, "txHash" | "outputIndex">) =>
  `${u.txHash}#${u.outputIndex}`;

export const pureAdaCandidates = (
  utxos: readonly UTxO[],
  exclusions: readonly UTxO[],
): UTxO[] => {
  const excluded = new Set(exclusions.map(outRefKey));
  return utxos
    .filter(
      (u) =>
        !excluded.has(outRefKey(u)) &&
        u.datum == null &&
        u.datumHash == null &&
        u.scriptRef == null &&
        Object.keys(u.assets).every((k) => k === "lovelace"),
    )
    .sort((a, b) =>
      a.assets.lovelace === b.assets.lovelace
        ? 0
        : a.assets.lovelace > b.assets.lovelace
          ? -1
          : 1,
    );
};

export const buildRetirementProofMaterial = async (
  originalId: OutputReference,
  payload: EventHistoryPayload,
  mode: "settle" | "refund",
  branchLevels: number,
) => {
  const deposit = "DepositPayload" in payload;
  const keyBytes = Buffer.from(Data.to(originalId, OutputReference), "hex");
  const info = deposit
    ? payload.DepositPayload.event.info
    : {
        ...payload.WithdrawalPayload.event.info,
        validity:
          mode === "refund"
            ? ("IncorrectWithdrawalSignature" as const)
            : ("WithdrawalIsValid" as const),
      };
  const infoCbor = aikenSerialisedPlutusDataCborPreservingMapOrder(
    deposit
      ? Data.to(payload.DepositPayload.event.info, DepositInfo)
      : Data.to(info as WithdrawalInfo, WithdrawalInfo),
  );
  const domain = deposit ? "DepositsRootDomain" : "WithdrawalsRootDomain";
  const valueBytes = Buffer.from(infoCbor, "hex");
  const singleton = await buildCountedRoot(domain, [
    { key: keyBytes, value: valueBytes },
  ]);
  const deep =
    branchLevels === 0
      ? undefined
      : syntheticDeepMembershipProof({
          key: keyBytes,
          value: valueBytes,
          branchLevels,
        });
  const phasRoot = deep?.transactionsPhasRoot ?? singleton.phasRoot;
  const count =
    deep === undefined ? singleton.count : BigInt(1 + 15 * branchLevels);
  const counted = {
    phasRoot,
    count,
    root: await Effect.runPromise(
      commitCountedRootProgram({ domain, phasRoot, count }),
    ),
  };
  const proof =
    deep === undefined
      ? await keyValuePhasProof(
          { ...singleton, root: phasRoot },
          keyBytes,
          valueBytes,
        )
      : Data.from(deep.proofCbor, Proof);
  return {
    deposit,
    counted,
    membership: { phas_root: phasRoot, count, proof },
  };
};
