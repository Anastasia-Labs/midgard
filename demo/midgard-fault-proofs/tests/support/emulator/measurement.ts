import {
  CML,
  Emulator,
  PROTOCOL_PARAMETERS_DEFAULT,
} from "@lucid-evolution/lucid";
import { expect } from "vitest";

import { EMULATOR_PROTOCOL_PARAMETERS } from "./protocol-parameters.js";

export type CompleteSignedTransactionMeasurement = {
  readonly completeSignedBytes: number;
  readonly l1ByteMargin: number;
  readonly executionMemory: bigint;
  readonly executionSteps: bigint;
  readonly inputCount: number;
  readonly referenceInputCount: number;
  readonly outputCount: number;
  readonly vkeyWitnessCount: number;
  readonly nativeScriptCount: number;
  readonly redeemerCount: number;
  readonly datumCount: number;
  readonly plutusV1ScriptCount: number;
  readonly plutusV2ScriptCount: number;
  readonly plutusV3ScriptCount: number;
};

export const measureCompleteSignedTransaction = (
  transactionCbor: string,
): CompleteSignedTransactionMeasurement => {
  const transaction = CML.Transaction.from_cbor_hex(transactionCbor);
  const body = transaction.body();
  const witnessSet = transaction.witness_set();
  const redeemers = witnessSet.redeemers()?.to_flat_format();
  let executionMemory = 0n;
  let executionSteps = 0n;
  for (let index = 0; index < (redeemers?.len() ?? 0); index += 1) {
    const exUnits = redeemers!.get(index).ex_units();
    executionMemory += exUnits.mem();
    executionSteps += exUnits.steps();
  }
  const completeSignedBytes = transactionCbor.length / 2;
  return {
    completeSignedBytes,
    l1ByteMargin: PROTOCOL_PARAMETERS_DEFAULT.maxTxSize - completeSignedBytes,
    executionMemory,
    executionSteps,
    inputCount: body.inputs().len(),
    referenceInputCount: body.reference_inputs()?.len() ?? 0,
    outputCount: body.outputs().len(),
    vkeyWitnessCount: witnessSet.vkeywitnesses()?.len() ?? 0,
    nativeScriptCount: witnessSet.native_scripts()?.len() ?? 0,
    redeemerCount: redeemers?.len() ?? 0,
    datumCount: witnessSet.plutus_datums()?.len() ?? 0,
    plutusV1ScriptCount: witnessSet.plutus_v1_scripts()?.len() ?? 0,
    plutusV2ScriptCount: witnessSet.plutus_v2_scripts()?.len() ?? 0,
    plutusV3ScriptCount: witnessSet.plutus_v3_scripts()?.len() ?? 0,
  };
};

export const captureEmulatorSubmission = async <T>(
  emulator: Emulator,
  operation: () => Promise<T>,
): Promise<{
  readonly result: T;
  readonly measurement: CompleteSignedTransactionMeasurement;
  readonly measurements: readonly CompleteSignedTransactionMeasurement[];
  readonly transactionCbors: readonly string[];
}> => {
  const submit = emulator.submitTx.bind(emulator);
  let measurement: CompleteSignedTransactionMeasurement | undefined;
  const measurements: CompleteSignedTransactionMeasurement[] = [];
  const transactionCbors: string[] = [];
  emulator.submitTx = async (transaction) => {
    measurement = measureCompleteSignedTransaction(transaction);
    measurements.push(measurement);
    transactionCbors.push(transaction);
    return submit(transaction);
  };
  try {
    const result = await operation();
    if (measurement === undefined) {
      throw new Error("Expected emulator operation to submit a transaction");
    }
    return { result, measurement, measurements, transactionCbors };
  } finally {
    emulator.submitTx = submit;
  }
};

/** Fail any later submission that exceeds the emulator's transaction limits. */
export const enforceTransactionLimits = (emulator: Emulator): void => {
  const submit = emulator.submitTx.bind(emulator);
  emulator.submitTx = async (cbor) => {
    const measurement = measureCompleteSignedTransaction(cbor);
    expect(measurement.completeSignedBytes).toBeLessThanOrEqual(
      EMULATOR_PROTOCOL_PARAMETERS.maxTxSize,
    );
    expect(measurement.executionMemory).toBeLessThanOrEqual(
      EMULATOR_PROTOCOL_PARAMETERS.maxTxExMem,
    );
    expect(measurement.executionSteps).toBeLessThanOrEqual(
      EMULATOR_PROTOCOL_PARAMETERS.maxTxExSteps,
    );
    return submit(cbor);
  };
};
