/**
 * Step-01 Arm 1 carriage for `fabricated_deposit` and `fabricated_withdrawal`:
 *
 * - Leaf value carriage (`ValueBytesCarriage`):
 *   - `InlineValueBytes(0)`: raw leaf bytes inline in the redeemer
 *   - `RefChunkValueBytes(1)`: raw leaf bytes split across reference-input `B chunk` inline datums
 *   - `RefInlineData(2)`: canonical Plutus Data leaf stored in a single reference-input inline datum
 * - Membership-by-hash carriage (`CarriedCountedMembershipByHash`):
 *   - Inline MPF proof (`RedeemerCarriedMembership(0)`)
 *   - Published chunked proof (`PublishedChunkMembership(1)`) verified via `mpf_chunked_verify`
 */

import {
  aikenSerialisedPlutusDataBytes,
  aikenSerialisedPlutusDataCborPreservingMapOrder,
} from "@al-ft/midgard-core/plutus-data-cbor";
import {
  type Proof,
  requireReferenceInputIndex,
} from "@al-ft/midgard-sdk/core";
import type {
  FabricatedDepositCarriedMembership,
  FabricatedDepositValueBytesCarriage,
} from "@al-ft/midgard-sdk/fraud-proof";
import {
  type BuildTxWithRedeemer,
  Data,
  type Network,
  type RedeemerContext,
  type Script,
  type TxBuilder,
  type UTxO,
} from "@lucid-evolution/lucid";

import {
  builtChunkReferenceIndices,
  chunkedMembershipClaimRedeemer,
  chunkedVerifyWithdrawalScript,
  type PublishedProofChunk,
} from "./proof-chunk-carriage.js";
import { phasMembershipRewardAddress } from "./runtime.js";
import {
  type FaultProofWitnessReferenceScripts,
  witnessWithdrawalValidatorCarriage,
} from "./witness-reference-scripts.js";

/** Default raw byte chunk size for `RefChunkValueBytes` (matching on-chain carriage). */
export const FABRICATED_EVENT_RAW_CHUNK_BYTES = 4_000;

/** How a fabricated-event step-01 Arm 1 transaction carries the committed leaf bytes. */
export type FabricatedEventLeafCarriage =
  | { readonly mode: "inline_bytes" }
  | { readonly mode: "ref_chunks"; readonly chunkUtxos: readonly UTxO[] }
  | { readonly mode: "ref_inline_data"; readonly dataUtxo: UTxO };

/** Splits raw leaf bytes into `B chunk` inline-datum CBORs for `RefChunkValueBytes`. */
export const splitFabricatedEventRawBytesIntoChunkDatums = (
  rawLeafHex: string,
  chunkBytes = FABRICATED_EVENT_RAW_CHUNK_BYTES,
): readonly string[] => {
  if (!Number.isSafeInteger(chunkBytes) || chunkBytes <= 0) {
    throw new Error("chunkBytes must be a positive safe integer");
  }
  const raw = Buffer.from(rawLeafHex, "hex");
  const datums: string[] = [];
  for (let offset = 0; offset < raw.length; offset += chunkBytes) {
    const slice = raw.subarray(offset, offset + chunkBytes);
    datums.push(aikenSerialisedPlutusDataBytes(slice).toString("hex"));
  }
  if (datums.length === 0) {
    datums.push(
      aikenSerialisedPlutusDataBytes(Buffer.alloc(0)).toString("hex"),
    );
  }
  return datums;
};

export type PreparedFabricatedEventArm1Carriage = {
  readonly referenceInputs: UTxO[];
  readonly excludedUtxos: UTxO[];
  readonly valueCarriageData: (
    ctx: RedeemerContext,
  ) => FabricatedDepositValueBytesCarriage;
  readonly membershipCarriageData: (
    ctx: RedeemerContext,
  ) => FabricatedDepositCarriedMembership;
  readonly attachWithdrawal: (tx: TxBuilder) => TxBuilder;
  readonly referenceScriptCandidates: readonly {
    readonly role: string;
    readonly utxo: UTxO | undefined;
    readonly expectedScript: Script;
  }[];
};

const verifyRefChunksMatchRawLeaf = (
  chunkUtxos: readonly UTxO[],
  rawLeafHex: string,
  label: string,
): void => {
  if (chunkUtxos.length === 0) {
    throw new Error(
      `${label}: RefChunkValueBytes requires at least one chunk UTxO.`,
    );
  }
  const assembled = chunkUtxos
    .map((utxo, index) => {
      if (utxo.datum == null) {
        throw new Error(
          `${label}: leaf chunk UTxO[${index.toString()}] has no inline datum.`,
        );
      }
      const decoded = Data.from(utxo.datum);
      if (typeof decoded !== "string") {
        throw new Error(
          `${label}: leaf chunk UTxO[${index.toString()}] inline datum is not a Plutus Data bytestring.`,
        );
      }
      return decoded.toLowerCase();
    })
    .join("");
  if (assembled !== rawLeafHex.toLowerCase()) {
    throw new Error(
      `${label}: RefChunkValueBytes chunks do not concatenate to the committed leaf bytes.`,
    );
  }
};

const verifyRefInlineDataMatchesRawLeaf = (
  dataUtxo: UTxO,
  rawLeafHex: string,
  label: string,
): void => {
  if (dataUtxo.datum == null) {
    throw new Error(`${label}: RefInlineData UTxO has no inline datum.`);
  }
  const serialised = aikenSerialisedPlutusDataCborPreservingMapOrder(
    dataUtxo.datum,
  );
  if (serialised !== rawLeafHex.toLowerCase()) {
    throw new Error(
      `${label}: RefInlineData inline datum serialiseData bytes do not match the committed leaf bytes.`,
    );
  }
};

export const prepareFabricatedEventArm1Carriage = ({
  rawLeafHex,
  keyCbor,
  phasRoot,
  membershipProof,
  valueCarriage,
  publishedProofChunks = [],
  blueprint,
  network,
  baseReferenceInputs,
  witnessReferenceScripts,
  label,
}: {
  readonly rawLeafHex: string;
  readonly keyCbor: string;
  readonly phasRoot: string;
  readonly membershipProof: Proof;
  readonly valueCarriage: FabricatedEventLeafCarriage;
  readonly publishedProofChunks?: readonly PublishedProofChunk[];
  readonly blueprint?: unknown;
  readonly network: Network;
  readonly baseReferenceInputs: readonly UTxO[];
  readonly witnessReferenceScripts?: FaultProofWitnessReferenceScripts;
  readonly label: string;
}): PreparedFabricatedEventArm1Carriage => {
  const normalizedLeafHex = rawLeafHex.toLowerCase();
  const leafReferenceInputs: UTxO[] = [];
  if (valueCarriage.mode === "ref_chunks") {
    verifyRefChunksMatchRawLeaf(
      valueCarriage.chunkUtxos,
      normalizedLeafHex,
      label,
    );
    leafReferenceInputs.push(...valueCarriage.chunkUtxos);
  } else if (valueCarriage.mode === "ref_inline_data") {
    verifyRefInlineDataMatchesRawLeaf(
      valueCarriage.dataUtxo,
      normalizedLeafHex,
      label,
    );
    leafReferenceInputs.push(valueCarriage.dataUtxo);
  }

  const carriedByChunks = publishedProofChunks.length > 0;
  const proofChunkUtxos = publishedProofChunks.map((chunk) => chunk.utxo);
  const excludedUtxos = [...leafReferenceInputs, ...proofChunkUtxos];

  let attachWithdrawal: (tx: TxBuilder) => TxBuilder = (tx) => tx;
  let witnessRefInputs: UTxO[] = [];
  let referenceScriptCandidates: readonly {
    readonly role: string;
    readonly utxo: UTxO | undefined;
    readonly expectedScript: Script;
  }[] = [];

  if (carriedByChunks) {
    if (blueprint === undefined) {
      throw new Error(
        `${label}: blueprint is required when using publishedProofChunks (mpf_chunked_verify).`,
      );
    }
    const chunkedVerifyScript = chunkedVerifyWithdrawalScript(blueprint);
    const witness = witnessWithdrawalValidatorCarriage({
      script: chunkedVerifyScript,
      referenceUtxo: witnessReferenceScripts?.chunkedVerifyWithdraw,
      label: `${label} chunked verify`,
    });
    const rewardAddress = phasMembershipRewardAddress(
      network,
      chunkedVerifyScript,
    );
    witnessRefInputs = [...witness.referenceInputs];
    referenceScriptCandidates = [
      {
        role: "V1 MPF chunked-verify withdrawal",
        utxo: witnessReferenceScripts?.chunkedVerifyWithdraw,
        expectedScript: chunkedVerifyScript,
      },
    ];
    attachWithdrawal = (tx) =>
      witness.attach(
        tx.withdraw(rewardAddress, 0n, ((ctx) =>
          chunkedMembershipClaimRedeemer({
            merkleRoot: phasRoot,
            keyBytes: keyCbor,
            valueBytes: normalizedLeafHex,
            orderedChunkReferenceInputIndices: builtChunkReferenceIndices({
              ctx,
              chunks: publishedProofChunks,
              label,
            }),
          })) satisfies BuildTxWithRedeemer),
      );
  }

  const referenceInputs = [
    ...baseReferenceInputs,
    ...leafReferenceInputs,
    ...proofChunkUtxos,
    ...witnessRefInputs,
  ];

  const valueCarriageData = (
    ctx: RedeemerContext,
  ): FabricatedDepositValueBytesCarriage => {
    if (valueCarriage.mode === "inline_bytes") {
      return { InlineValueBytes: { bytes: normalizedLeafHex } };
    }
    if (valueCarriage.mode === "ref_chunks") {
      return {
        RefChunkValueBytes: {
          ordered_chunk_reference_input_indices: valueCarriage.chunkUtxos.map(
            (utxo) =>
              requireReferenceInputIndex(ctx, utxo, `${label} leaf chunk`),
          ),
        },
      };
    }
    return {
      RefInlineData: {
        data_ref_input_index: requireReferenceInputIndex(
          ctx,
          valueCarriage.dataUtxo,
          `${label} inline data leaf`,
        ),
      },
    };
  };

  const membershipCarriageData = (
    ctx: RedeemerContext,
  ): FabricatedDepositCarriedMembership => ({
    phas_root: phasRoot,
    membership: carriedByChunks
      ? {
          PublishedChunkMembership: [
            {
              ordered_chunk_reference_input_indices: builtChunkReferenceIndices(
                {
                  ctx,
                  chunks: publishedProofChunks,
                  label,
                },
              ),
            },
          ],
        }
      : {
          RedeemerCarriedMembership: {
            membership_proof: membershipProof,
          },
        },
  });

  return {
    referenceInputs,
    excludedUtxos,
    valueCarriageData,
    membershipCarriageData,
    attachWithdrawal,
    referenceScriptCandidates,
  };
};
