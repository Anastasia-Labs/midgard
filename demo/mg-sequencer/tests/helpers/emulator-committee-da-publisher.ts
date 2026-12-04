import { maxDaPayloadInnerBytes } from "@al-ft/midgard-core/da-payload-sizing";
import { DA_TRANSPORT_LIMITS } from "@al-ft/midgard-core/da-transport";
import { DaError, type DaPublisher } from "@al-ft/midgard-da";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { Data, type LucidEvolution } from "@lucid-evolution/lucid";

import {
  daLocalSigners,
  packLocalCommitteeSignatures,
} from "../../src/da/local-signers.js";
import { TEST_AVAILABILITY_PARAMETERS } from "./availability-challenge.js";

/**
 * Dev/emulator DA cosigner seed.
 *
 * The emulator's DA params carry a 2-of-2 committee (the governed floor for two
 * members), so a commit proof needs two genuine signatures. There is no
 * committee peer in the emulator, so the harness holds the second key itself
 * and passes it as `DA_COSIGNER_SEED_PHRASE`. The same seed must reach both the
 * bootstrap that writes the committee and the publisher that signs against it.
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
  const committeeContracts = SDK.requireCommitteeMidgardValidators(contracts);
  const daParamsUnit = SDKDa.daParamsUnit(committeeContracts.daParamsGovernor);
  const daBondPoolUnit = SDKDa.daBondPoolUnit(
    committeeContracts.daBondPool.policyId,
  );
  const signers = daLocalSigners({
    L1_OPERATOR_SEED_PHRASE: operatorSeedPhrase,
    DA_COSIGNER_SEED_PHRASE: cosignerSeedPhrase,
    NETWORK: "Preprod",
  });
  return {
    scheme: "committee-v1",
    deploymentIdentity: contracts.hubOracle.policyId.toLowerCase(),
    maxEnvelopeBytes: DA_TRANSPORT_LIMITS.maxPayloadBytes,
    maxPayloadInnerBytes: (mode = "zstd") => maxDaPayloadInnerBytes(mode),
    fetch: async () => {
      throw new DaError(
        "unsupported",
        "Emulator committee DA publisher does not serve foreign block fetches",
      );
    },
    preflight: async () => ({
      scheme: "committee-v1",
      ok: true,
      detail: "in-process emulator committee DA publisher",
    }),
    publish: async ({ headerHash, payloadEnvelopeCbor }) => {
      const [[daParamsUtxo], [daBondPoolUtxo]] = await Promise.all([
        lucid.utxosAtWithUnit(
          committeeContracts.daParamsGovernor.spendingScriptAddress,
          daParamsUnit,
        ),
        lucid.utxosAtWithUnit(
          committeeContracts.daBondPool.spendingScriptAddress,
          daBondPoolUnit,
        ),
      ]);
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
      const signaturesHex = packLocalCommitteeSignatures(
        signers,
        daParamsDatum.committee,
        SDKDa.daAvailabilityAttestationMessage(availabilityCommitment),
      );
      return SDKDa.makeCommitteeDaCommitProof({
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
      });
    },
  };
};
