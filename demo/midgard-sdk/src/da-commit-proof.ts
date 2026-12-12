import { MAX_COMMIT_BLOCKS } from "@al-ft/midgard-core/da-blob";
import { asDataType } from "@al-ft/midgard-core/lucid-data";
import { type BuildTxWithRedeemer, Data } from "@lucid-evolution/lucid";

import { HeaderHashSchema } from "./ledger-state.js";
import { requireReferenceInputIndex } from "./tx-context-redeemer.js";

export const CELESTIA_DA_COMMITMENT_BYTE_LENGTH = 40;

/**
 * One entry of the ordered withdraw-zero redeemer checked by `state_queue_yields.commit`.
 * `header_hash` and `da_commitment` are bound to the newly appended
 * `StateQueueNode`; `proof` is interpreted only by the deployment's chosen
 * `da_verifier` script.
 */
export const DaVerifierRedeemerSchema = Data.Object({
  header_hash: HeaderHashSchema,
  da_commitment: Data.Bytes(),
  proof: Data.Any(),
});
export type DaVerifierRedeemer = Data.Static<typeof DaVerifierRedeemerSchema>;
export const DaVerifierRedeemer = asDataType<DaVerifierRedeemer>(
  DaVerifierRedeemerSchema,
);

export { MAX_COMMIT_BLOCKS };

/** One withdrawal supplies a proof for each consecutive new state queue node. */
export const DaVerifierRedeemersSchema = Data.Array(DaVerifierRedeemerSchema, {
  minItems: 1,
  maxItems: MAX_COMMIT_BLOCKS,
});
export type DaVerifierRedeemers = Data.Static<typeof DaVerifierRedeemersSchema>;
export const DaVerifierRedeemers = asDataType<DaVerifierRedeemers>(
  DaVerifierRedeemersSchema,
);

/** Lucid-free outref identity for DA verifier extra reference inputs. */
export type DaOutRef = {
  readonly txHash: string;
  readonly outputIndex: number;
};

/** Final transaction layout passed to `DaCommitProof.encodeVerifierRedeemer`. */
export type DaCommitTxLayout = {
  refInputIndexOf(outRef: DaOutRef): number;
};

/**
 * Scheme-neutral commitment proof handed from the modular DA package (or an
 * emulator fixture) into `buildCommitBlockHeaderTxProgram`.
 */
export type DaCommitProof = {
  readonly scheme: "committee-v1" | "celestia-v1";
  readonly daCommitment: Buffer;
  readonly verifierScriptHash: string;
  readonly extraRefInputs: readonly DaOutRef[];
  /** Additional Cardano payment key hashes required in `required_signers`. */
  readonly extraRequiredSigners?: readonly string[];
  encodeVerifierRedeemer(layout: DaCommitTxLayout): string;
};

/** DA adapters encode one entry. Only the transaction builder knows their order. */
export const daVerifierWithdrawal =
  (proofs: readonly DaCommitProof[]): BuildTxWithRedeemer =>
  (ctx) => {
    const layout: DaCommitTxLayout = {
      refInputIndexOf: (ref) =>
        Number(requireReferenceInputIndex(ctx, ref, "DA verifier")),
    };
    return Data.to(
      proofs.map((proof) => Data.from(proof.encodeVerifierRedeemer(layout))),
    );
  };

/** Encode a 40-byte Celestia DA commitment: `height (8B BE > 0) || share_commitment (32B)`. */
export const encodeCelestiaDaCommitment = (
  height: bigint,
  shareCommitment: Uint8Array,
): Buffer => {
  if (height <= 0n || height > 0xffff_ffff_ffff_ffffn) {
    throw new Error(
      `Celestia DA commitment height must fit in positive uint64: ${height.toString()}`,
    );
  }
  if (shareCommitment.length !== 32) {
    throw new Error(
      `Celestia share commitment must be 32 bytes, received ${String(shareCommitment.length)}`,
    );
  }
  const out = Buffer.alloc(CELESTIA_DA_COMMITMENT_BYTE_LENGTH);
  out.writeBigUInt64BE(height, 0);
  Buffer.from(shareCommitment).copy(out, 8);
  return out;
};

/** Decode a 40-byte Celestia DA commitment into `{ height, shareCommitment }`. */
export const decodeCelestiaDaCommitment = (
  bytes: Uint8Array,
): { readonly height: bigint; readonly shareCommitment: Buffer } => {
  if (bytes.length !== CELESTIA_DA_COMMITMENT_BYTE_LENGTH) {
    throw new Error(
      `Celestia DA commitment must be ${String(CELESTIA_DA_COMMITMENT_BYTE_LENGTH)} bytes, received ${String(bytes.length)}`,
    );
  }
  const buf = Buffer.from(bytes);
  const height = buf.readBigUInt64BE(0);
  if (height <= 0n) {
    throw new Error("Celestia DA commitment height must be positive");
  }
  return {
    height,
    shareCommitment: Buffer.from(buf.subarray(8, 40)),
  };
};

export const encodeCelestiaDaVerifierRedeemer = (params: {
  readonly headerHash: string;
  readonly daCommitmentHex: string;
}): string =>
  Data.to(
    {
      header_hash: params.headerHash,
      da_commitment: params.daCommitmentHex,
      proof: 0n,
    },
    DaVerifierRedeemer,
  );

const VERIFICATION_KEY_HASH_HEX_REGEX = /^[0-9a-f]{56}$/u;

export const normalizeVerificationKeyHash = (
  value: string,
  label: string,
): string => {
  const normalized = value.trim().toLowerCase();
  if (!VERIFICATION_KEY_HASH_HEX_REGEX.test(normalized)) {
    throw new Error(
      `Invalid ${label}: expected 28-byte (56-hex) VerificationKeyHash, got "${value}"`,
    );
  }
  return normalized;
};

/** Build a `DaCommitProof` for Phase-1 `celestia-v1`. */
export const makeCelestiaDaCommitProof = (params: {
  readonly verifierScriptHash: string;
  readonly headerHash: string;
  readonly height: bigint;
  readonly shareCommitment: Uint8Array;
  /** Optional 28-byte (56-hex) Cardano PKH required in `required_signers`. */
  readonly authorityKeyHash?: string;
}): DaCommitProof => {
  const daCommitment = encodeCelestiaDaCommitment(
    params.height,
    params.shareCommitment,
  );
  const daCommitmentHex = daCommitment.toString("hex");
  const extraRequiredSigners =
    params.authorityKeyHash === undefined
      ? undefined
      : [
          normalizeVerificationKeyHash(
            params.authorityKeyHash,
            "celestia authority key hash",
          ),
        ];
  return {
    scheme: "celestia-v1",
    daCommitment,
    verifierScriptHash: params.verifierScriptHash,
    extraRefInputs: [],
    ...(extraRequiredSigners === undefined ? {} : { extraRequiredSigners }),
    encodeVerifierRedeemer: () =>
      encodeCelestiaDaVerifierRedeemer({
        headerHash: params.headerHash,
        daCommitmentHex,
      }),
  };
};
