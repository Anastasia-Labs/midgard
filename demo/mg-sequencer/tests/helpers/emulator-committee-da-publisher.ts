import { type DaPublisher, InMemoryDaBackend } from "@al-ft/midgard-da";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { Data, type LucidEvolution } from "@lucid-evolution/lucid";

import {
  committeeSignerIndex,
  daLocalSigners,
} from "../../src/da/local-signers.js";
import { TEST_AVAILABILITY_PARAMETERS } from "./availability-challenge.js";

/**
 * Dev/emulator DA cosigner seed.
 *
 * The emulator's DA params carry a 2-of-2 committee (the governed floor for two
 * members), so an attestation needs two genuine signatures. There is
 * no committee peer in the emulator, so the harness holds the second key itself
 * and passes it as `DA_COSIGNER_SEED_PHRASE`; the node then signs once per
 * locally held key. The same seed must reach both the bootstrap that writes the
 * committee and the node config that attests against it.
 */
export const EMULATOR_DA_COSIGNER_SEED_PHRASE =
  "second salad helmet humble left noise inform person swamp surround twice animal fitness sing laundry saddle stove guess cabin rural kidney reject oil fee";

/**
 * In-process `committee-v1` `DaPublisher` for emulator tests: signs the real
 * availability commitment over `payloadEnvelopeCbor` with the emulator's local
 * 2-of-2 committee keys against the live `da_params` and `da_bond_pool` UTxOs.
 */
export const createEmulatorCommitteeDaPublisher = ({
  lucid,
  contracts,
  operatorSeedPhrase,
  cosignerSeedPhrase = EMULATOR_DA_COSIGNER_SEED_PHRASE,
  responseGeometry = TEST_AVAILABILITY_PARAMETERS.response_geometry,
}: {
  readonly lucid: LucidEvolution;
  readonly contracts: SDK.MidgardValidators;
  readonly operatorSeedPhrase: string;
  readonly cosignerSeedPhrase?: string;
  readonly responseGeometry?: SDKDa.DaAvailabilityResponseGeometry;
}): DaPublisher => {
  const backend = new InMemoryDaBackend({
    scheme: "committee-v1",
    deploymentIdentity: contracts.hubOracle.policyId,
    verifierScriptHash: contracts.daVerifier.withdrawalScriptHash,
    verifyEmbeddedHeader: false,
  });
  return {
    scheme: "committee-v1",
    deploymentIdentity: backend.deploymentIdentity,
    maxEnvelopeBytes: backend.maxEnvelopeBytes,
    maxPayloadInnerBytes: (mode) => backend.maxPayloadInnerBytes(mode),
    fetch: (ref, opts) => backend.fetch(ref, opts),
    preflight: () => backend.preflight(),
    publish: async ({ headerHash, payloadEnvelopeCbor }) => {
      const committeeContracts =
        SDK.requireCommitteeMidgardValidators(contracts);
      const [daParamsUtxo] = await lucid.utxosAtWithUnit(
        committeeContracts.daParamsGovernor.spendingScriptAddress,
        SDKDa.daParamsUnit(committeeContracts.daParamsGovernor),
      );
      const [daBondPoolUtxo] = await lucid.utxosAtWithUnit(
        committeeContracts.daBondPool.spendingScriptAddress,
        SDKDa.daBondPoolUnit(committeeContracts.daBondPool.policyId),
      );
      if (daParamsUtxo?.datum == null || daBondPoolUtxo === undefined) {
        throw new Error(
          "Missing emulator DA params or DA bond pool UTxO for committee commit proof",
        );
      }
      const daParamsDatum = Data.from(daParamsUtxo.datum, SDKDa.DaParamsDatum);
      const availabilityCommitment = SDKDa.buildDaAvailabilityCommitment({
        deploymentIdentity: contracts.hubOracle.policyId,
        headerHash,
        payload: payloadEnvelopeCbor,
        responseGeometry,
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
          if (signerIndex === null) {
            throw new Error(
              "Emulator DA signer is absent from the deployed DA committee",
            );
          }
          return { signerIndex, signatureHex: signer.sign(message) };
        })
        .sort((a, b) => a.signerIndex - b.signerIndex)
        .map(
          ({ signerIndex, signatureHex }) =>
            signerIndex.toString(16).padStart(2, "0") + signatureHex,
        )
        .join("");
      return {
        scheme: "committee-v1",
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
      };
    },
  };
};
