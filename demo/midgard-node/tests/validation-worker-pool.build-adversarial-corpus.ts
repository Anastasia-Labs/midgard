import { readFileSync } from "node:fs";
import { resolve } from "node:path";
import { pathToFileURL } from "node:url";

import { MidgardRedeemerTag } from "@al-ft/midgard-validation/midgard-redeemers";
import type { PhaseBResultWithPatch } from "@al-ft/midgard-validation/phase-b";
import type {
  PhaseAResult,
  PhaseAValidatedTx,
} from "@al-ft/midgard-validation/types";

import {
  FUNDED_OUTPUT_LOVELACE,
  hashScriptWitness,
  makeNativeTx,
  makeOutput,
  makeProtectedScriptOutput,
  makeQueued,
  makeRedeemersCbor,
  outRefFromByte,
  outRefFromTxId,
  plutusV3ScriptWitness,
} from "../../midgard-validation/tests/validation-fixtures.js";

export const workerEntry = pathToFileURL(resolve("dist/validation.js"));

const alwaysSucceedsBlueprint = JSON.parse(
  readFileSync(resolve("blueprints/always-succeeds/plutus.json"), "utf8"),
) as {
  readonly validators: readonly {
    readonly title: string;
    readonly compiledCode: string;
  }[];
};

export const alwaysSucceedsScriptBytes = Buffer.from(
  alwaysSucceedsBlueprint.validators.find(
    (validator) => validator.title === "midgard.deposit_spend.else",
  )?.compiledCode ?? "",
  "hex",
);

export const buildAdversarialCorpus = () => {
  if (alwaysSucceedsScriptBytes.length === 0) {
    throw new Error("missing always-succeeds Plutus spend fixture");
  }
  const shared = outRefFromByte(0x31);
  const parentInput = outRefFromByte(0x32);
  const invalidSignatureInput = outRefFromByte(0x33);
  const scriptInput = outRefFromByte(0x34);
  const budgetInput = outRefFromByte(0x35);
  const cycleLeftInput = outRefFromByte(0x36);
  const cycleRightInput = outRefFromByte(0x37);
  const script = plutusV3ScriptWitness(alwaysSucceedsScriptBytes);
  const scriptHash = hashScriptWitness(script);
  // Each tx moves a min-ADA funded output, so Phase B judges more than its
  // value.
  const fundedTx = (options: Parameters<typeof makeNativeTx>[0]) =>
    makeNativeTx({ outputs: [makeOutput(FUNDED_OUTPUT_LOVELACE)], ...options });
  const parent = fundedTx({ spendInputs: [parentInput] });
  const fixtures = [
    fundedTx({ spendInputs: [shared] }),
    fundedTx({ spendInputs: [shared], validityIntervalEnd: 10n }),
    parent,
    fundedTx({ spendInputs: [outRefFromTxId(parent.txId)] }),
    fundedTx({
      spendInputs: [invalidSignatureInput],
      invalidVkeyWitness: true,
    }),
    fundedTx({
      spendInputs: [scriptInput],
      scriptWitnesses: [script],
      redeemerTxWitsPreimageCbor: makeRedeemersCbor([
        { tag: MidgardRedeemerTag.Spend, index: 0n },
      ]),
      scriptLanguages: ["PlutusV3"],
    }),
    fundedTx({
      spendInputs: [budgetInput],
      scriptWitnesses: [script],
      redeemerTxWitsPreimageCbor: makeRedeemersCbor([
        {
          tag: MidgardRedeemerTag.Spend,
          index: 0n,
          exUnits: [0n, 0n],
        },
      ]),
      scriptLanguages: ["PlutusV3"],
    }),
    fundedTx({ spendInputs: [cycleLeftInput] }),
    fundedTx({ spendInputs: [cycleRightInput] }),
  ];
  return {
    queued: fixtures.map((fixture, index) =>
      makeQueued(fixture.txId, fixture.txCbor, BigInt(index)),
    ),
    preState: new Map<string, Buffer>([
      [shared.toString("hex"), makeOutput(FUNDED_OUTPUT_LOVELACE)],
      [parentInput.toString("hex"), makeOutput(FUNDED_OUTPUT_LOVELACE)],
      [
        invalidSignatureInput.toString("hex"),
        makeOutput(FUNDED_OUTPUT_LOVELACE),
      ],
      [
        scriptInput.toString("hex"),
        makeProtectedScriptOutput(scriptHash, FUNDED_OUTPUT_LOVELACE),
      ],
      [
        budgetInput.toString("hex"),
        makeProtectedScriptOutput(scriptHash, FUNDED_OUTPUT_LOVELACE),
      ],
      [cycleLeftInput.toString("hex"), makeOutput(FUNDED_OUTPUT_LOVELACE)],
      [cycleRightInput.toString("hex"), makeOutput(FUNDED_OUTPUT_LOVELACE)],
    ]),
    cycleTxIds: [
      fixtures[7]!.txId.toString("hex"),
      fixtures[8]!.txId.toString("hex"),
    ] as const,
  };
};

export const injectDefensiveCycle = (
  candidates: readonly PhaseAValidatedTx[],
  cycleTxIds: readonly [string, string],
): readonly PhaseAValidatedTx[] => {
  const byId = new Map(
    candidates.map((candidate) => [
      candidate.ledgerTx.txId.toString("hex"),
      candidate,
    ]),
  );
  const left = byId.get(cycleTxIds[0]);
  const right = byId.get(cycleTxIds[1]);
  if (left === undefined || right === undefined) {
    throw new Error("cycle fixtures did not survive Phase A");
  }
  const leftConsumes = right.graph.produced[0]!.outref.toString("hex");
  const rightConsumes = left.graph.produced[0]!.outref.toString("hex");
  return candidates.map((candidate) => {
    const txIdHex = candidate.ledgerTx.txId.toString("hex");
    if (txIdHex === cycleTxIds[0]) {
      return {
        ...candidate,
        graph: {
          ...candidate.graph,
          spentOutRefHexes: [leftConsumes],
          referenceOutRefHexes: [],
        },
      };
    }
    if (txIdHex === cycleTxIds[1]) {
      return {
        ...candidate,
        graph: {
          ...candidate.graph,
          spentOutRefHexes: [rightConsumes],
          referenceOutRefHexes: [],
        },
      };
    }
    return candidate;
  });
};

export const normalizeVerdict = (
  phaseA: PhaseAResult,
  phaseB: PhaseBResultWithPatch,
) => ({
  acceptedTxIds: phaseB.accepted.map((candidate) =>
    candidate.ledgerTx.txId.toString("hex"),
  ),
  rejected: [...phaseA.rejected, ...phaseB.rejected].map((rejection) => ({
    txId: rejection.txId.toString("hex"),
    code: rejection.code,
    detail: rejection.detail,
  })),
  statePatch: phaseB.statePatch,
});
