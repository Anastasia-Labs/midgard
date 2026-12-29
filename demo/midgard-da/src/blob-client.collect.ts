import {
  buildDaCommitmentV1,
  type DaCommitmentV1Build,
  DaCommitmentV1Error,
  type DaCommitmentV1Geometry,
} from "@al-ft/midgard-core/da-commitment";

import { verifyAndPackCommitteeWitnesses } from "./engine/committee-commitment.js";
import { DaError } from "./errors.js";
import type { CommitteeCommitL1Context } from "./ports.js";

/** Require the current bond before sealing a block. */
export const checkPool = (context: CommitteeCommitL1Context): void => {
  if (context.poolStatus !== "Bonded") {
    throw new DaError(
      "pool_under_backed",
      `DA bond pool is not Bonded (status=${context.poolStatus})`,
    );
  }
  const backing = context.poolLovelace - context.poolFloorLovelace;
  if (backing < context.daBondLovelace) {
    throw new DaError(
      "pool_under_backed",
      `DA bond pool backing ${backing.toString()} lovelace is below da_bond_lovelace ${context.daBondLovelace.toString()}`,
    );
  }
};

/** `CommitmentV1` of a block's blobs in manifest order. */
export const daBlockCommitment = (input: {
  readonly deploymentIdentity: string;
  readonly headerHash: string;
  readonly blobs: readonly Uint8Array[];
  readonly geometry: DaCommitmentV1Geometry;
}): DaCommitmentV1Build => {
  try {
    return buildDaCommitmentV1({
      ...input,
      deploymentIdentity: input.deploymentIdentity.toLowerCase(),
    });
  } catch (error) {
    if (error instanceof DaCommitmentV1Error) {
      throw new DaError("invalid_input", error.message);
    }
    throw error;
  }
};

export type DaAttestationCollector = {
  /** Resolves with the packed witnesses once `threshold` signers count;
   * rejects if a witness cannot be checked at all. */
  readonly packed: Promise<Buffer>;
  /** Takes one attestation for this block's header. */
  offer(signerIndex: number, signature: Uint8Array): void;
};

/**
 * Counts attestations for one block. Each is checked against the block's
 * commitment and the committee keys; a signer counts once, and an index
 * outside the committee or a bad signature does not count.
 */
export const collectDaAttestations = (input: {
  readonly commitment: DaCommitmentV1Build;
  readonly blockTimeMs: bigint;
  readonly committeeVkeysHex: string;
  readonly threshold: number;
}): DaAttestationCollector => {
  const witnesses = new Map<number, Buffer>();
  let resolve!: (packed: Buffer) => void;
  let reject!: (error: unknown) => void;
  const packed = new Promise<Buffer>((onPacked, onFailed) => {
    resolve = onPacked;
    reject = onFailed;
  });
  const check = (witness: Buffer) =>
    verifyAndPackCommitteeWitnesses({
      commitment: input.commitment.commitment,
      blockTimeMs: input.blockTimeMs,
      commitmentCbor: input.commitment.cbor,
      committeeVkeysHex: input.committeeVkeysHex,
      witnesses: [witness],
    });

  const take = async (signerIndex: number, signature: Uint8Array) => {
    const needed = () =>
      witnesses.size < input.threshold && !witnesses.has(signerIndex);
    if (!needed()) return;
    const witness = Buffer.concat([Buffer.of(signerIndex), signature]);
    const { validCount, packedWitnesses } = await check(witness);
    // Another verification may have completed while this one awaited.
    if (validCount !== 1 || !needed()) return;
    witnesses.set(signerIndex, packedWitnesses);
    if (witnesses.size === input.threshold) {
      // Each verified witness starts with its unique one-byte signer index.
      resolve(Buffer.concat([...witnesses.values()].sort(Buffer.compare)));
    }
  };

  return {
    packed,
    offer(signerIndex, signature) {
      take(signerIndex, signature).catch(reject);
    },
  };
};
