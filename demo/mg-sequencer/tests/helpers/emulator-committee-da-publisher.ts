import { CommitteeDaBackend, type DaPublisher } from "@al-ft/midgard-da";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import type { LucidEvolution } from "@lucid-evolution/lucid";

import { makeCommitteeL1ReadPort } from "../../src/da/da-backend.js";
import { daLocalSigners } from "../../src/da/local-signers.js";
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
 * The node's `committee-v1` publisher (`CommitteeDaBackend`) for emulator
 * tests. The emulator has no committee peers, so each of its two local
 * committee keys stands in for one: it rebuilds the availability commitment
 * from the submitted payload and signs it as a member does. The commit context
 * is read from the emulator chain through the node's own L1 read port, so the
 * proof the `da_verifier` checks is the one the node builds.
 */
export const createEmulatorCommitteeDaPublisher = ({
  lucid,
  contracts,
  operatorSeedPhrase,
  cosignerSeedPhrase = EMULATOR_DA_COSIGNER_SEED_PHRASE,
  availabilityParameters = TEST_AVAILABILITY_PARAMETERS,
}: {
  readonly lucid: LucidEvolution;
  readonly contracts: SDK.MidgardValidators;
  readonly operatorSeedPhrase: string;
  readonly cosignerSeedPhrase?: string;
  readonly availabilityParameters?: SDKDa.DaAvailabilityParameters;
}): DaPublisher => {
  const deploymentIdentity = contracts.hubOracle.policyId;
  const geometry = availabilityParameters.response_geometry;
  // The committee is stored in ascending key order; a witness names its key
  // by that position.
  const members = [
    ...daLocalSigners({
      L1_OPERATOR_SEED_PHRASE: operatorSeedPhrase,
      DA_COSIGNER_SEED_PHRASE: cosignerSeedPhrase,
      NETWORK: "Preprod",
    }),
  ].sort((a, b) => (a.verificationKeyHex < b.verificationKeyHex ? -1 : 1));
  const held = new Map<string, Buffer>();
  return new CommitteeDaBackend({
    deploymentIdentity,
    verifierScriptHash: contracts.daVerifier.withdrawalScriptHash,
    responseGeometry: {
      chunkByteLength: Number(geometry.chunk_byte_length),
      trancheByteLength: Number(geometry.tranche_byte_length),
      maxTrancheCount: Number(geometry.max_tranche_count),
    },
    libp2p: {
      peers: members.map((member) => ({ peerId: member.role })),
      submitPayload: async (peer, request) => {
        const signerIndex = members.findIndex(
          (member) => member.role === peer.peerId,
        );
        const commitment = SDKDa.buildDaAvailabilityCommitment({
          deploymentIdentity,
          headerHash: request.headerHash,
          payload: request.payloadEnvelopeCbor,
          responseGeometry: geometry,
        });
        const signature = members[signerIndex]!.sign(
          SDKDa.daAvailabilityAttestationMessage(commitment),
        );
        held.set(request.headerHash, request.payloadEnvelopeCbor);
        return {
          accepted: true,
          signatureWitness: Buffer.concat([
            Buffer.from([signerIndex]),
            Buffer.from(signature, "hex"),
          ]),
        };
      },
      fetchPayload: async (_peer, headerHash) => held.get(headerHash) ?? null,
    },
    l1Read: makeCommitteeL1ReadPort(
      lucid,
      SDK.requireCommitteeMidgardValidators(contracts),
      availabilityParameters,
    ),
  });
};
