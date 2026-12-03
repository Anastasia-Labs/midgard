import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { Data, type UTxO } from "@lucid-evolution/lucid";

import { requireUtxoWithUnit } from "../emulator/emulator-context.js";
import type {
  SetupContracts,
  SetupLucid,
} from "../emulator/setup-tx.setup-units.js";

/**
 * Signs a real `committee-v1` `DaCommitProof` against the canonical emulator
 * deployment's `da_params` and `da_bond_pool` UTxOs.
 */
export const makeCanonicalCommitteeDaCommitProofFactory = (input: {
  readonly lucid: SetupLucid;
  readonly contracts: Pick<
    SDK.CommitteeMidgardValidators,
    "hubOracle" | "daParamsGovernor" | "daBondPool" | "daVerifier"
  >;
  readonly responseGeometry: Readonly<{
    chunkByteLength: number;
    trancheByteLength: number;
    maxTrancheCount: number;
  }>;
  readonly operatorSeedPhrase: string;
  readonly cosignerSeedPhrase: string;
  readonly daVerifierScriptRef: UTxO;
}): NonNullable<SetupContracts["daCommitProofFactory"]> => {
  const {
    lucid,
    contracts,
    responseGeometry,
    operatorSeedPhrase,
    cosignerSeedPhrase,
    daVerifierScriptRef,
  } = input;
  return async (headerHash: string) => {
    const { committeeSignerIndex, daLocalSigners } = await import(
      "mg-sequencer/da/local-signers"
    );
    const daParamsUtxo = await requireUtxoWithUnit(
      lucid,
      contracts.daParamsGovernor.spendingScriptAddress,
      SDKDa.daParamsUnit(contracts.daParamsGovernor),
      "canonical DA params",
    );
    const daParamsDatum = Data.from(daParamsUtxo.datum!, SDKDa.DaParamsDatum);
    const daBondPoolUtxo = await requireUtxoWithUnit(
      lucid,
      contracts.daBondPool.spendingScriptAddress,
      SDKDa.daBondPoolUnit(contracts.daBondPool.policyId),
      "canonical DA bond pool",
    );
    const availabilityCommitment = SDKDa.buildDaAvailabilityCommitment({
      deploymentIdentity: contracts.hubOracle.policyId,
      headerHash,
      payload: new Uint8Array([0x01]),
      responseGeometry: {
        chunk_byte_length: BigInt(responseGeometry.chunkByteLength),
        tranche_byte_length: BigInt(responseGeometry.trancheByteLength),
        max_tranche_count: BigInt(responseGeometry.maxTrancheCount),
      },
    });
    const daCommitmentHex = SDKDa.daAvailabilityCommitmentHash(
      availabilityCommitment,
    );
    const message = SDKDa.daAvailabilityAttestationMessage(
      availabilityCommitment,
    );
    const signaturesHex = daLocalSigners({
      L1_OPERATOR_SEED_PHRASE: operatorSeedPhrase,
      DA_COSIGNER_SEED_PHRASE: cosignerSeedPhrase,
      NETWORK: "Preprod",
    })
      .map((signer) => {
        const signerIndex = committeeSignerIndex(
          daParamsDatum.committee,
          signer.verificationKeyHex,
        );
        if (signerIndex === null)
          throw new Error("Fixture signer absent from canonical DA params");
        return { signerIndex, signatureHex: signer.sign(message) };
      })
      .sort((a, b) => a.signerIndex - b.signerIndex)
      .map(
        ({ signerIndex, signatureHex }) =>
          signerIndex.toString(16).padStart(2, "0") + signatureHex,
      )
      .join("");
    return {
      daCommitProof: {
        scheme: "committee-v1" as const,
        daCommitment: Buffer.from(daCommitmentHex, "hex"),
        verifierScriptHash: contracts.daVerifier.withdrawalScriptHash,
        extraRefInputs: [
          {
            txHash: daParamsUtxo.txHash,
            outputIndex: daParamsUtxo.outputIndex,
          },
          {
            txHash: daBondPoolUtxo.txHash,
            outputIndex: daBondPoolUtxo.outputIndex,
          },
        ],
        encodeVerifierRedeemer: ({ refInputIndexOf }) =>
          SDKDa.encodeCommitteeDaVerifierRedeemer({
            headerHash,
            daCommitmentHex,
            availabilityCommitment,
            daParamsRefInputIndex: refInputIndexOf({
              txHash: daParamsUtxo.txHash,
              outputIndex: daParamsUtxo.outputIndex,
            }),
            poolRefInputIndex: refInputIndexOf({
              txHash: daBondPoolUtxo.txHash,
              outputIndex: daBondPoolUtxo.outputIndex,
            }),
            signaturesHex,
          }),
      },
      daVerifierExtraRefInputs: [daParamsUtxo, daBondPoolUtxo],
      daVerifierScriptRef,
    };
  };
};
