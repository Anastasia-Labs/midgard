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
  const daParamsUnit = SDKDa.daParamsUnit(contracts.daParamsGovernor);
  const daBondPoolUnit = SDKDa.daBondPoolUnit(contracts.daBondPool.policyId);
  const geometry = SDKDa.availabilityResponseGeometry(responseGeometry);
  let signerStatePromise:
    | Promise<{
        readonly signers: ReturnType<
          typeof import("mg-sequencer/da/local-signers").daLocalSigners
        >;
        readonly packLocalCommitteeSignatures: typeof import("mg-sequencer/da/local-signers").packLocalCommitteeSignatures;
      }>
    | undefined;
  const loadSignerState = () =>
    (signerStatePromise ??= import("mg-sequencer/da/local-signers").then(
      ({ daLocalSigners, packLocalCommitteeSignatures }) => ({
        signers: daLocalSigners({
          L1_OPERATOR_SEED_PHRASE: operatorSeedPhrase,
          DA_COSIGNER_SEED_PHRASE: cosignerSeedPhrase,
          NETWORK: "Preprod",
        }),
        packLocalCommitteeSignatures,
      }),
    ));
  return async (headerHash: string, blockTime: bigint) => {
    const [
      { signers, packLocalCommitteeSignatures },
      daParamsUtxo,
      daBondPoolUtxo,
    ] = await Promise.all([
      loadSignerState(),
      requireUtxoWithUnit(
        lucid,
        contracts.daParamsGovernor.spendingScriptAddress,
        daParamsUnit,
        "canonical DA params",
      ),
      requireUtxoWithUnit(
        lucid,
        contracts.daBondPool.spendingScriptAddress,
        daBondPoolUnit,
        "canonical DA bond pool",
      ),
    ]);
    const daParamsDatum = Data.from(daParamsUtxo.datum!, SDKDa.DaParamsDatum);
    const availabilityCommitment = SDKDa.buildDaAvailabilityCommitment({
      deploymentIdentity: contracts.hubOracle.policyId,
      headerHash,
      payload: new Uint8Array([0x01]),
      responseGeometry: geometry,
    });
    const signaturesHex = packLocalCommitteeSignatures(
      signers,
      daParamsDatum.committee,
      SDKDa.daAvailabilityAttestationMessage(availabilityCommitment, blockTime),
    );
    return {
      daCommitProof: SDKDa.makeCommitteeDaCommitProof({
        verifierScriptHash: contracts.daVerifier.withdrawalScriptHash,
        availabilityCommitment,
        daParamsOutRef: {
          txHash: daParamsUtxo.txHash,
          outputIndex: daParamsUtxo.outputIndex,
        },
        poolOutRef: {
          txHash: daBondPoolUtxo.txHash,
          outputIndex: daBondPoolUtxo.outputIndex,
        },
        signaturesHex,
      }),
      daVerifierExtraRefInputs: [daParamsUtxo, daBondPoolUtxo],
      daVerifierScriptRef,
    };
  };
};
