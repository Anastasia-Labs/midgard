import { readFileSync } from "node:fs";
import { fileURLToPath } from "node:url";

import { h28, h32 } from "@al-ft/midgard-test-support/hex";
import { Constr, Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import { buildMissingSignatureChain } from "../src/fraud-proof/contracts/families/missing-signature.js";
import { buildSharedFaultProofContracts } from "../src/fraud-proof/contracts/shared.js";
import * as SDK from "../src/index.js";

const proof: SDK.Proof = [];
const bodyOpening = {
  BodyFieldOpening: {
    native_tx_compact_cbor: "80",
    carriage: { Inline: { preimage: "80" } },
  },
} as const;
const witnessOpening = {
  WitnessFieldOpening: {
    native_tx_compact_cbor: "80",
    witness_set: {
      addr_tx_wits_hash: h32(0x11),
      script_tx_wits_hash: h32(0x22),
      redeemer_tx_wits_hash: h32(0x33),
    },
    carriage: { RawUtxo: { ref_input_index: 4n } },
  },
} as const;

const roundTrip = <T>(value: T, schema: Parameters<typeof Data.to>[1]): T =>
  Data.from(Data.to(value, schema), schema) as T;

describe("missing-signature v1 SDK wire twins", () => {
  it("round-trips every step state and argument in Plutarch field order", () => {
    const step01 = {
      input_index: 0n,
      output_index: 1n,
      hub_ref_input_index: 2n,
      state_queue_node_ref_input_index: 3n,
      native_tx_id: h32(0x44),
      l2_transaction_source_cbor: "80",
      transactions_phas_root: h32(0x55),
      tx_membership_proof: proof,
    };
    expect(roundTrip(step01, SDK.MissingSignatureStep01Args)).toEqual(step01);

    const step02State = {
      verified_tx_id: h32(0x44),
      verified_witness_set_hash: h32(0x66),
    };
    const step02Args = {
      input_index: 0n,
      output_index: 1n,
      required_signers_opening: bodyOpening,
      bad_required_signer_hash_index: 2n,
    };
    expect(roundTrip(step02State, SDK.MissingSignatureStep02State)).toEqual(
      step02State,
    );
    expect(roundTrip(step02Args, SDK.MissingSignatureStep02Args)).toEqual(
      step02Args,
    );

    const step04State = {
      missing_required_signer_hash: h28(0x77),
      ...step02State,
      field_walk_checkpoint_hash: "",
    };
    const step04Scan = {
      Scan: {
        input_index: 0n,
        output_index: 1n,
        addr_tx_wits_opening: witnessOpening,
        checkpoint_cbor: null,
      },
    };
    const step04Finalize = {
      Finalize: {
        input_index: 0n,
        output_index: 1n,
        fraud_proof_mint_redeemer_index: 0n,
        addr_tx_wits_opening: witnessOpening,
        checkpoint_cbor: "aa".repeat(53),
      },
    };
    expect(roundTrip(step04State, SDK.MissingSignatureStep04State)).toEqual(
      step04State,
    );
    expect(roundTrip(step04Scan, SDK.MissingSignatureStep04Args)).toEqual(
      step04Scan,
    );
    expect(roundTrip(step04Finalize, SDK.MissingSignatureStep04Args)).toEqual(
      step04Finalize,
    );

    expect(
      (
        SDK.MissingSignatureStep01SpendRedeemerSchema as {
          anyOf: readonly unknown[];
        }
      ).anyOf,
    ).toHaveLength(3);

    const chunkedStep01: SDK.MissingSignatureStep01CarriedSpendRedeemer = {
      Continue: [
        {
          PublishedChunkInclusion: [
            {
              input_index: 0n,
              output_index: 1n,
              hub_ref_input_index: 2n,
              state_queue_node_ref_input_index: 3n,
              native_tx_id: h32(0x44),
              l2_transaction_source_cbor: "80",
              transactions_phas_root: h32(0x55),
              ordered_chunk_reference_input_indices: [4n, 5n, 6n, 7n],
            },
          ],
        },
      ],
    };
    const chunkedRaw = Data.from(
      Data.to(chunkedStep01, SDK.MissingSignatureStep01CarriedSpendRedeemer),
    );
    expect(chunkedRaw).toBeInstanceOf(Constr);
    expect((chunkedRaw as Constr<Data>).index).toBe(1);
    expect(
      roundTrip(chunkedStep01, SDK.MissingSignatureStep01CarriedSpendRedeemer),
    ).toEqual(chunkedStep01);

    const forcedAcceptedStep01: SDK.MissingSignatureStep01CarriedSpendRedeemer =
      {
        ForcedAcceptedContinue: {
          input_index: 0n,
          output_index: 1n,
          header: {
            prevUtxosRoot: h32(0x01),
            utxosRoot: h32(0x02),
            withdrawalsRoot: h32(0x03),
            forcedTransactionsRoot: h32(0x04),
            transactionsRoot: h32(0x05),
            depositsRoot: h32(0x06),
            transitionTraceRoot: h32(0x07),
            eventToStepRoot: h32(0x08),
            validationTracesRoot: h32(0x0d),
            withdrawalCount: 0n,
            forcedTransactionCount: 1n,
            l2TransactionCount: 1n,
            depositCount: 0n,
            totalEventCount: 1n,
            transitionStepCount: 1n,
            validationTraceCount: 0n,
            startTime: 1000n,
            endTime: 2000n,
            blockSlot: 10n,
            expectedNetworkId: 0n,
            minFeeA: 0n,
            minFeeB: 0n,
            totalFees: 0n,
            prevHeaderHash: h28(0x09),
            operatorVkey: h28(0x0a),
            protocolVersion: 1n,
          },
          membership: {
            phas_root: h32(0x0b),
            key: { transactionId: h32(0x0c), outputIndex: 0n },
            value: {
              tx_id: h32(0x44),
              submitted_source: {
                compact_cbor: "80",
                witness_set_compact_cbor: "80",
                field_preimage_lengths_cbor: "80",
              },
              verdict: "ForcedTxValid",
            },
            proof,
          },
        },
      };
    const forcedAcceptedRaw = Data.from(
      Data.to(
        forcedAcceptedStep01,
        SDK.MissingSignatureStep01CarriedSpendRedeemer,
      ),
    );
    expect(forcedAcceptedRaw).toBeInstanceOf(Constr);
    expect((forcedAcceptedRaw as Constr<Data>).index).toBe(3);
    expect(
      roundTrip(
        forcedAcceptedStep01,
        SDK.MissingSignatureStep01CarriedSpendRedeemer,
      ),
    ).toEqual(forcedAcceptedStep01);

    // Dual-arity step-02 & step-04 datum codecs: legacy 2-/4-field (srcKind=0)
    // and forced-accepted 3-/5-field (srcKind=1).
    const prover = h28(0xaa);
    const legacyStep02Cbor = SDK.encodeMissingSignatureStep02Datum({
      fraud_prover: prover,
      data: step02State,
    });
    const forcedStep02Cbor = SDK.encodeMissingSignatureStep02Datum({
      fraud_prover: prover,
      data: { ...step02State, source_kind: 1n },
    });
    expect(
      (
        (
          (Data.from(legacyStep02Cbor) as Constr<Data>)
            .fields[1] as Constr<Data>
        ).fields[0] as Constr<Data>
      ).fields,
    ).toHaveLength(2);
    expect(
      (
        (
          (Data.from(forcedStep02Cbor) as Constr<Data>)
            .fields[1] as Constr<Data>
        ).fields[0] as Constr<Data>
      ).fields,
    ).toHaveLength(3);
    expect(SDK.decodeMissingSignatureStep02Datum(legacyStep02Cbor)).toEqual({
      fraud_prover: prover,
      data: { ...step02State, source_kind: 0n },
    });
    expect(SDK.decodeMissingSignatureStep02Datum(forcedStep02Cbor)).toEqual({
      fraud_prover: prover,
      data: { ...step02State, source_kind: 1n },
    });

    const legacyStep04Cbor = SDK.encodeMissingSignatureStep04Datum({
      fraud_prover: prover,
      data: step04State,
    });
    const forcedStep04Cbor = SDK.encodeMissingSignatureStep04Datum({
      fraud_prover: prover,
      data: { ...step04State, source_kind: 1n },
    });
    expect(
      (
        (
          (Data.from(legacyStep04Cbor) as Constr<Data>)
            .fields[1] as Constr<Data>
        ).fields[0] as Constr<Data>
      ).fields,
    ).toHaveLength(4);
    expect(
      (
        (
          (Data.from(forcedStep04Cbor) as Constr<Data>)
            .fields[1] as Constr<Data>
        ).fields[0] as Constr<Data>
      ).fields,
    ).toHaveLength(5);
    expect(SDK.decodeMissingSignatureStep04Datum(legacyStep04Cbor)).toEqual({
      fraud_prover: prover,
      data: { ...step04State, source_kind: 0n },
    });
    expect(SDK.decodeMissingSignatureStep04Datum(forcedStep04Cbor)).toEqual({
      fraud_prover: prover,
      data: { ...step04State, source_kind: 1n },
    });
  });

  it("pins canonical field-7 checkpoints and rejects unreachable thread state", () => {
    const checkpoint = SDK.missingSignatureFieldWalkCheckpoint({
      txId: h32(0x22),
      itemCount: 140,
      totalLength: 2 + 140 * 103,
      nextItemIndex: 32,
    });
    expect(checkpoint.checkpointCbor).toHaveLength(106);
    expect(checkpoint.checkpointCbor).toBe(
      `865820${h32(0x22)}4107430038564300008c4300002043000ce2`,
    );
    expect(checkpoint.checkpointHash).toMatch(/^[0-9a-f]{64}$/u);
    expect(
      SDK.resolveMissingSignatureFieldWalkCheckpoint({
        txId: h32(0x22),
        itemCount: 140,
        totalLength: 2 + 140 * 103,
        committedHash: checkpoint.checkpointHash,
      }),
    ).toStrictEqual(checkpoint);
    expect(() =>
      SDK.resolveMissingSignatureFieldWalkCheckpoint({
        txId: h32(0x22),
        itemCount: 140,
        totalLength: 2 + 140 * 103,
        committedHash: h32(0xff),
      }),
    ).toThrow(/not reachable/u);
  });

  it("pins the vkey lift and test-independent asset name", () => {
    const vkey = "99".repeat(32);
    const hash = SDK.missingSignatureVkeyHash(vkey);
    expect(hash).toMatch(/^[0-9a-f]{56}$/u);
    expect(
      SDK.missingSignatureThreadTokenAssetName("0000000e", "cc".repeat(28)),
    ).toBe(`0000000e${"cc".repeat(28)}`);
  });
});

describe("missing-signature deployment parameter sensitivity", () => {
  it("rebinds every main step when only the fraud-proof policy changes", async () => {
    const blueprint = SDK.parseFaultProofBlueprint(
      JSON.parse(
        readFileSync(
          process.env.MIDGARD_REAL_BLUEPRINT_PATH ??
            fileURLToPath(
              new URL("../../../onchain/plutarch/plutus.json", import.meta.url),
            ),
          "utf8",
        ),
      ) as unknown,
    );
    const params = {
      blueprint,
      network: "Preprod" as const,
      hubOraclePolicyId: h28(0x55),
      fraudProofCataloguePolicyId: h28(0x66),
    };
    const shared = await Effect.runPromise(
      buildSharedFaultProofContracts(params),
    );
    const chain = await Effect.runPromise(
      buildMissingSignatureChain({ ...params, ...shared }),
    );
    // Keep the computation-thread policy, token address and certificate policy
    // fixed: a public rebuild would also change dependent shared identities.
    const rebound = await Effect.runPromise(
      buildMissingSignatureChain({
        ...params,
        ...shared,
        fraudProof: { ...shared.fraudProof, policyId: h28(0x99) },
      }),
    );
    expect(chain.steps).toHaveLength(3);
    expect(rebound.steps).toHaveLength(3);
    const hashes = chain.steps.map((step) => step.spendingScriptHash);
    for (const [index, step] of rebound.steps.entries()) {
      expect(
        step.spendingScriptHash,
        `step ${String(index + 1)} must rebind`,
      ).not.toBe(hashes[index]);
      expect(
        hashes,
        "no main-step identity may survive the policy change",
      ).not.toContain(step.spendingScriptHash);
    }
  });
});
