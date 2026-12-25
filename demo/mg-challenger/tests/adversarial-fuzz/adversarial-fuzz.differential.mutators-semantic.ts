import * as CoreCodec from "@al-ft/midgard-core/codec";
import { makeOutput } from "@al-ft/midgard-validation/tests/validation-fixtures";

import {
  type DifferentialMutator,
  l2Mut,
  makePlutusTxOn,
  makePubkeyTxOn,
  replaceOrPushL2,
  safeFeeFor,
  takeEntry,
} from "./adversarial-fuzz.differential.mutators.js";
import {
  buildDaalInputCrossingTx,
  entryValue,
  makeBalancedOutput,
  makeDistinctSortedHashes28,
  makeEnterpriseAddressBytes,
  makeLovelaceOutput,
  makeSyntheticOutRef,
  withExtraPredecessorEntries,
} from "./adversarial-fuzz.mutations-early-tx.js";
import {
  corruptFirstAddressWitnessSignature,
  distinctHash28,
  EMPTY_FIELD_PREIMAGE,
  makeNativeScriptWitness,
  makeRedeemerItem,
  plutusV3IntegrityHash,
} from "./adversarial-fuzz.mutations-late-helpers.js";
import type { CanonicalLedgerEntry } from "./adversarial-fuzz.types.js";
import {
  makeMultiAssetOutputCbor,
  makeSignedNativeTx,
} from "./adversarial-fuzz.world-builder.js";

export const SEMANTIC_MUTATORS: readonly DifferentialMutator[] = Object.freeze([
  {
    name: "sem_drop_spend_inputs",
    apply: async (state) => {
      const built = makeSignedNativeTx({
        spendInputs: [],
        outputs: [],
        fee: safeFeeFor(state.world),
        signers: [state.world.primaryKey.privateKey],
      });
      state.l2Txs.push({
        txId: built.txId,
        txCbor: built.txCbor,
        kind: "custom",
        mutated: true,
      });
      return "empty spend_inputs";
    },
  },
  l2Mut("sem_duplicate_or_overlap_input", "pubkey", (w, e, rng) => {
    const overlap = rng.int(2) === 0;
    const ref = w.protectedEntry.outRef;
    return [
      makePubkeyTxOn(w, e, {
        referenceInputs: overlap ? [e.outRef] : [ref, ref],
      }),
      overlap ? "spend/ref overlap" : "duplicate ref input",
    ];
  }),
  {
    name: "sem_nonexistent_spend_or_ref_input",
    apply: async (state, _ctx, rng) => {
      if (rng.int(2) === 0) {
        const built = makeSignedNativeTx({
          spendInputs: [makeSyntheticOutRef(rng, rng.int(4))],
          outputs: [makeLovelaceOutput(state.world, 5_000_000n)],
          fee: safeFeeFor(state.world),
          signers: [state.world.primaryKey.privateKey],
        });
        state.l2Txs.push({
          txId: built.txId,
          txCbor: built.txCbor,
          kind: "custom",
          mutated: true,
        });
        return "nonexistent spend input";
      }
      replaceOrPushL2(state, "pubkey", (e) =>
        makePubkeyTxOn(state.world, e, {
          referenceInputs: [makeSyntheticOutRef(rng, rng.int(4))],
        }),
      );
      return "nonexistent ref input";
    },
  },
  {
    name: "sem_bad_validity_interval",
    apply: async (state, _ctx, rng) => {
      const variant = rng.int(3);
      const entry = takeEntry(state.freePubkey, "bad-range");
      state.deferredSlotBuilds.push((slot) => {
        const range =
          variant === 0
            ? {
                validityIntervalStart: slot + 50n,
                validityIntervalEnd: CoreCodec.MIDGARD_POSIX_TIME_NONE,
              }
            : variant === 1 && slot >= 10n
              ? {
                  validityIntervalStart: CoreCodec.MIDGARD_POSIX_TIME_NONE,
                  validityIntervalEnd: slot - 5n,
                }
              : {
                  validityIntervalStart: slot + 20n,
                  validityIntervalEnd: slot + 10n,
                };
        const built = makePubkeyTxOn(state.world, entry, range);
        state.l2Txs.push({
          txId: built.txId,
          txCbor: built.txCbor,
          kind: "custom",
          mutated: true,
        });
      });
      return `bad validity interval v=${variant.toString()}`;
    },
  },
  l2Mut("sem_wrong_network_id", "pubkey", (w, e, rng) => {
    const scalar = rng.int(2) === 0;
    const fee = safeFeeFor(w);
    const addr = scalar
      ? w.primaryKey.addressBytes
      : makeEnterpriseAddressBytes(1, w.primaryKey.keyHash);
    return [
      makePubkeyTxOn(w, e, {
        fee,
        outputs: [makeBalancedOutput(e, addr, fee)],
        ...(scalar ? { networkId: 1n } : {}),
      }),
      scalar ? "body networkId=1" : "output network tag 1",
    ];
  }),
  l2Mut("sem_underpay_fee", "pubkey", (w, e, rng) => {
    const cap = w.minFeeB > 20_000n ? w.minFeeB - 20_000n : 0n;
    const lowFee = cap > 0n ? rng.bigintBetween(0n, cap) : 0n;
    return [
      makePubkeyTxOn(w, e, {
        fee: lowFee,
        outputs: [makeBalancedOutput(e, w.primaryKey.addressBytes, lowFee)],
      }),
      `underpaid fee=${lowFee.toString()}`,
    ];
  }),
  l2Mut("sem_corrupt_ed25519_signature", "pubkey", (w, e) => [
    corruptFirstAddressWitnessSignature(makePubkeyTxOn(w, e).txCbor),
    "corrupted Ed25519 signature",
  ]),
  l2Mut("sem_add_unsigned_required_signer", "pubkey", (w, e, rng) => [
    makePubkeyTxOn(w, e, {
      requiredSignerItems: [distinctHash28(rng, w.primaryKey.keyHash)],
    }),
    "unsigned required_signer",
  ]),
  l2Mut("sem_drop_spend_input_signer", "pubkey", (w, e) => [
    makePubkeyTxOn(w, e, { signers: [w.secondaryKey.privateKey] }),
    "spend input missing owner signer",
  ]),
  l2Mut("sem_drop_protected_output_signer", "pubkey", (w, e) => {
    const fee = safeFeeFor(w);
    return [
      makePubkeyTxOn(w, e, {
        fee,
        outputs: [
          makeBalancedOutput(
            e,
            CoreCodec.protectMidgardAddress(w.secondaryKey.addressBytes),
            fee,
          ),
        ],
      }),
      "protected output missing signer",
    ];
  }),
  {
    name: "sem_false_native_script_witness",
    apply: async (state, _ctx, rng) => {
      const w = state.world;
      const unsat = makeNativeScriptWitness({
        type: "sig",
        keyHash: w.secondaryKey.keyHash,
      });
      if (rng.int(2) === 0) {
        replaceOrPushL2(state, "pubkey", (e) =>
          makePubkeyTxOn(w, e, { scriptWitnesses: [unsat.witnessCbor] }),
        );
        return "false field-6 native script";
      }
      const refE: CanonicalLedgerEntry = {
        outRef: makeSyntheticOutRef(rng, 0),
        output: makeMultiAssetOutputCbor({
          addressBytes: w.primaryKey.addressBytes,
          lovelace: 5_000_000n,
          referenceScriptCbor: unsat.witnessCbor,
        }),
      };
      const lockE: CanonicalLedgerEntry = {
        outRef: makeSyntheticOutRef(rng, 1),
        output: makeOutput(
          6_000_000n,
          Buffer.concat([Buffer.from([0x70]), unsat.hashBytes]),
        ),
      };
      state.world = withExtraPredecessorEntries(w, [refE, lockE]);
      const fee = safeFeeFor(state.world);
      const built = makeSignedNativeTx({
        spendInputs: [lockE.outRef],
        referenceInputs: [refE.outRef],
        outputs: [makeBalancedOutput(lockE, w.primaryKey.addressBytes, fee)],
        fee,
        signers: [w.primaryKey.privateKey],
      });
      state.l2Txs.push({
        txId: built.txId,
        txCbor: built.txCbor,
        kind: "custom",
        mutated: true,
      });
      return "unsatisfied execution native ref script";
    },
  },
  l2Mut("sem_omit_required_redeemer", "plutusV3", (w, e) => [
    makePlutusTxOn(w, e, {
      redeemerTxWitsPreimageCbor: EMPTY_FIELD_PREIMAGE,
      scriptDataHashOverride: plutusV3IntegrityHash(EMPTY_FIELD_PREIMAGE),
    }),
    "omitted Spend(0) redeemer",
  ]),
  l2Mut("sem_add_unused_redeemer", "plutusV3", (w, e) => {
    const red = CoreCodec.encodeMidgardFieldPreimage([
      makeRedeemerItem("Spend", 0n),
      makeRedeemerItem("Spend", 1n),
    ]);
    return [
      makePlutusTxOn(w, e, {
        redeemerTxWitsPreimageCbor: red,
        scriptDataHashOverride: plutusV3IntegrityHash(red),
      }),
      "extra unused Spend(1) redeemer",
    ];
  }),
  l2Mut("sem_add_unused_script_witness", "pubkey", (w, e) => [
    makePubkeyTxOn(w, e, { scriptWitnesses: [w.nativeScriptWitness] }),
    "unused native script witness",
  ]),
  l2Mut("sem_omit_script_source", "plutusV3", (w, e) => {
    const fee = safeFeeFor(w);
    return [
      makeSignedNativeTx({
        spendInputs: [e.outRef],
        outputs: [makeBalancedOutput(e, w.primaryKey.addressBytes, fee)],
        fee,
      }),
      "omitted PlutusV3 script source",
    ];
  }),
  l2Mut(
    "sem_corrupt_or_drop_script_integrity_hash",
    "plutusV3",
    (w, e, rng) => {
      const drop = rng.int(2) === 0;
      const red = CoreCodec.encodeMidgardFieldPreimage([
        makeRedeemerItem("Spend", 0n),
      ]);
      const bad = Buffer.from(plutusV3IntegrityHash(red));
      bad[0] = bad[0]! ^ 0xff;
      if (bad.every((b) => b === 0)) bad[1] = 0x01;
      return [
        makePlutusTxOn(w, e, {
          redeemerTxWitsPreimageCbor: red,
          scriptDataHashOverride: drop ? null : bad,
        }),
        drop ? "dropped scriptIntegrityHash" : "corrupted scriptIntegrityHash",
      ];
    },
  ),
  l2Mut("sem_unsort_or_untagged_observers", "pubkey", (w, e, rng) => {
    if (rng.int(2) === 0) {
      const [lo, hi] = makeDistinctSortedHashes28(rng);
      return [
        makePubkeyTxOn(w, e, {
          networkId: 0n,
          observerItems: [hi, lo],
          scriptDataHashOverride: null,
        }),
        "unsorted observers",
      ];
    }
    const nz = rng.bytes(32);
    nz[0] = nz[0]! | 0x01;
    return [
      makePubkeyTxOn(w, e, {
        networkId: CoreCodec.MIDGARD_NATIVE_NETWORK_ID_NONE,
        observerItems: [rng.bytes(28)],
        scriptDataHashOverride: nz,
      }),
      "observer on untagged network",
    ];
  }),
  l2Mut("sem_underfund_min_ada", "pubkey", (w, e, rng) => {
    const fee = safeFeeFor(w);
    const dust = rng.bigintBetween(50_000n, 200_000n);
    return [
      makePubkeyTxOn(w, e, {
        fee,
        outputs: [
          makeLovelaceOutput(w, dust),
          makeLovelaceOutput(w, entryValue(e).lovelace - fee - dust),
        ],
      }),
      `dust ${dust.toString()} < min-ADA`,
    ];
  }),
  l2Mut("sem_value_not_preserved", "pubkey", (w, e, rng) => {
    const fee = safeFeeFor(w);
    const delta = rng.bigintBetween(1n, 500_000n);
    const inflate = rng.int(2) === 0;
    const bal = entryValue(e).lovelace - fee;
    return [
      makePubkeyTxOn(w, e, {
        fee,
        outputs: [makeLovelaceOutput(w, inflate ? bal + delta : bal - delta)],
      }),
      `value imbalance ${inflate ? "+" : "-"}${delta.toString()}`,
    ];
  }),
  l2Mut("sem_unauthorized_mint", "pubkey", (w, e, rng) => {
    const fee = safeFeeFor(w);
    const policyId = rng.bytes(28);
    const assetName = Buffer.from("fuzz", "ascii");
    return [
      makePubkeyTxOn(w, e, {
        fee,
        outputs: [
          makeMultiAssetOutputCbor({
            addressBytes: w.primaryKey.addressBytes,
            lovelace: entryValue(e).lovelace - fee,
            assets: new Map([
              [
                policyId.toString("hex"),
                new Map([[assetName.toString("hex"), 1n]]),
              ],
            ]),
          }),
        ],
        mintPreimageCbor: CoreCodec.encodeMidgardFieldPreimageForField({
          fieldIndex: 5,
          items: [{ policyId, assets: [{ assetName, quantity: 1n }] }],
        }),
      }),
      "unauthorized mint",
    ];
  }),
  {
    name: "sem_mint_or_distinct_asset_limit",
    apply: async (state, _ctx, rng) => {
      if (rng.int(2) === 0) {
        const item = Buffer.concat([
          Buffer.from([0x82, 0x58, 0x1c]),
          rng.bytes(28),
          Buffer.from([0xb9, 0x40, 0x01, 0x40, 0x01]),
        ]);
        replaceOrPushL2(state, "pubkey", (e) =>
          makePubkeyTxOn(state.world, e, {
            mintPreimageCbor: CoreCodec.encodeMidgardFieldPreimage([item]),
          }),
        );
        return "mint declared asset limit > 16,384";
      }
      const built = buildDaalInputCrossingTx(rng, state.world);
      state.world = built.world;
      state.l2Txs.push({
        txId: built.txId,
        txCbor: built.txCbor,
        kind: "custom",
        mutated: true,
      });
      return "11 balanced inputs accumulate 16,896 > 16,384 assets";
    },
  },
]);
