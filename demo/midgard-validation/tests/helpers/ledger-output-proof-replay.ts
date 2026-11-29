import {
  buildMidgardLedgerOutputProofTrace,
  encodeMidgardLedgerOutputProofControl,
  encodeMidgardLedgerOutputScanControl,
  isExactMidgardLedgerOutputProofTerminal,
  MidgardLedgerOutputProofStages,
  nextMidgardCekDataTraverseSpan,
  traceMidgardLedgerOutputScan,
} from "@al-ft/midgard-core";
import {
  decodeMidgardDatum,
  encodeMidgardTxOutput,
} from "@al-ft/midgard-core/codec";
import {
  deriveLedgerOutputProofStepClaims,
  ledgerOutputProofDatumRoleIndex,
} from "@al-ft/midgard-fault-proofs/ledger-output-proof-plan";
import { expect } from "vitest";

import { plutusDataToCborHex } from "../../src/plutus-data.js";
import { ledgerOutputProofWitnessData } from "../../src/validation-machine-data.ledger-output-proof-witness-data.js";
import * as vectors from "../fixtures/ledger-output-proof-replay.vectors.mjs";

// The `src/` side of the ledger output proof replay golden channel. The rows
// are `tests/fixtures/ledger-output-proof-replay.vectors.mjs`; each is driven
// through `src/` and must still exhibit its hand-written claims. The generator
// (`scripts/generate-ledger-output-proof-replay-goldens.mjs`) writes each
// row's values into `onchain/aiken/lib/midgard/ledger-output-proof-datum.test.ak`,
// where the typed and split on-chain steps replay each witness list to the
// same terminal control, and its `--check` holds that module to the builder.

const twins: vectors.LedgerOutputProofReplayTwinsV1 = {
  buildMidgardLedgerOutputProofTrace,
  decodeMidgardDatum,
  deriveLedgerOutputProofStepClaims,
  encodeMidgardLedgerOutputProofControl,
  encodeMidgardLedgerOutputScanControl,
  encodeMidgardTxOutput,
  isExactMidgardLedgerOutputProofTerminal,
  ledgerOutputProofDatumRoleIndex,
  MidgardLedgerOutputProofStages,
  nextMidgardCekDataTraverseSpan,
  plutusDataToCborHex,
  traceMidgardLedgerOutputScan,
  witnessData: ledgerOutputProofWitnessData,
};

/** Drives `row` of `family` through `src/`: the row's claims hold. */
export const expectReplayVector = (
  row: vectors.LedgerOutputProofReplayRowV1,
  family: vectors.LedgerOutputProofReplayFamilyV1,
): void => {
  const vector = vectors.ledgerOutputProofReplayVector(row, family, twins);
  expect(vectors.ledgerOutputProofReplayClaimProblems(row, vector)).toEqual([]);
};

/** Drives refusal `row` through `src/`: the row's claims hold. */
export const expectRefusalVector = (
  row: vectors.LedgerOutputProofRefusalRowV1,
): void => {
  const vector = vectors.ledgerOutputProofRefusalVector(row, twins);
  expect(vectors.ledgerOutputProofRefusalClaimProblems(row, vector)).toEqual(
    [],
  );
};
