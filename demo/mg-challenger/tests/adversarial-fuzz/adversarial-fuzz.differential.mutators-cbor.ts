import * as CoreCodec from "@al-ft/midgard-core/codec";

import {
  type DifferentialMutator,
  l2Mut,
  makePlutusTxOn,
  makePubkeyTxOn,
  safeFeeFor,
  takeEntry,
} from "./adversarial-fuzz.differential.mutators.js";
import {
  buildValidBodyTemplate,
  entryValue,
  makeBalancedOutput,
  makeLovelaceOutput,
  signCustomBodyNativeTx,
} from "./adversarial-fuzz.mutations-early-tx.js";
import {
  makeRedeemerItem,
  NON_CANONICAL_REDEEMER_DATA,
  plutusV3IntegrityHash,
} from "./adversarial-fuzz.mutations-late-helpers.js";
import {
  makeMultiAssetOutputCbor,
  makeSignedNativeTx,
} from "./adversarial-fuzz.world-builder.js";

export const CBOR_MUTATORS: readonly DifferentialMutator[] = Object.freeze([
  l2Mut("cbor_non_canonical_output_header", "pubkey", (w, e) => {
    const fee = safeFeeFor(w);
    const out = makeBalancedOutput(e, w.primaryKey.addressBytes, fee);
    return [
      makePubkeyTxOn(w, e, {
        fee,
        outputs: [Buffer.concat([Buffer.from([0xb8, 0x02]), out.subarray(1)])],
      }),
      "non-minimal output header 0xb802",
    ];
  }),
  l2Mut("cbor_dup_map_key_output", "pubkey", (w, e) => {
    const fee = safeFeeFor(w);
    const d = CoreCodec.encodeCborBytes(
      CoreCodec.encodeMidgardDatum({
        kind: "inline",
        cbor: CoreCodec.encodeCbor(0n),
      }),
    );
    const bad = CoreCodec.encodeCborMapRaw([
      [
        CoreCodec.encodeCborUnsigned(0n),
        CoreCodec.encodeCborBytes(w.primaryKey.addressBytes),
      ],
      [
        CoreCodec.encodeCborUnsigned(1n),
        CoreCodec.encodeMidgardValue({
          lovelace: entryValue(e).lovelace - fee,
          assets: new Map(),
        }),
      ],
      [CoreCodec.encodeCborUnsigned(2n), d],
      [CoreCodec.encodeCborUnsigned(2n), d],
    ]);
    return [
      makePubkeyTxOn(w, e, { fee, outputs: [bad] }),
      "duplicate map key-2 in output",
    ];
  }),
  l2Mut("cbor_truncated_or_trailing_output", "pubkey", (w, e, rng) => {
    const fee = safeFeeFor(w);
    const out = makeBalancedOutput(e, w.primaryKey.addressBytes, fee);
    const trunc = rng.int(2) === 0;
    const bad = trunc
      ? out.subarray(0, out.length - 1)
      : Buffer.concat([out, Buffer.from([0x00])]);
    return [
      makePubkeyTxOn(w, e, { fee, outputs: [bad] }),
      trunc ? "truncated output CBOR" : "trailing 0x00 output CBOR",
    ];
  }),
  l2Mut("cbor_non_canonical_mint_item", "pubkey", (w, e, rng) => {
    const zero = rng.int(2) === 0;
    const item = Buffer.concat([
      Buffer.from([0x82, 0x58, 0x1c]),
      rng.bytes(28),
      zero
        ? Buffer.from([0xa1, 0x40, 0x00])
        : Buffer.from([0xa2, 0x41, 0x02, 0x01, 0x41, 0x01, 0x01]),
    ]);
    return [
      makePubkeyTxOn(w, e, {
        mintPreimageCbor: CoreCodec.encodeMidgardFieldPreimage([item]),
      }),
      zero ? "zero-qty mint item" : "unsorted mint assets",
    ];
  }),
  l2Mut("cbor_non_canonical_redeemer_data", "plutusV3", (w, e) => {
    const red = CoreCodec.encodeMidgardFieldPreimage([
      makeRedeemerItem("Spend", 0n, NON_CANONICAL_REDEEMER_DATA),
    ]);
    return [
      makePlutusTxOn(w, e, {
        redeemerTxWitsPreimageCbor: red,
        scriptDataHashOverride: plutusV3IntegrityHash(red),
      }),
      "non-canonical redeemer 0x1800",
    ];
  }),
  {
    name: "cbor_non_canonical_field_envelope",
    apply: async (state, _ctx, rng) => {
      const envs = [
        Buffer.from([0x98, 0x00]),
        Buffer.from([0x9f, 0xff]),
        Buffer.from([0x80, 0x00]),
      ];
      const badEnv = envs[rng.int(envs.length)]!;
      const e = takeEntry(state.freePubkey, "raw-env");
      const fee = safeFeeFor(state.world);
      const body = buildValidBodyTemplate(state.world, fee, {
        spendInputsPreimageCbor: CoreCodec.encodeMidgardFieldPreimage([
          e.outRef,
        ]),
        outputsPreimageCbor: CoreCodec.encodeMidgardFieldPreimage([
          makeBalancedOutput(e, state.world.primaryKey.addressBytes, fee),
        ]),
        requiredSignersPreimageCbor: badEnv,
      });
      const built = signCustomBodyNativeTx({
        body,
        signers: [state.world.primaryKey.privateKey],
        rawEnvelope: true,
      });
      state.l2Txs.push({
        txId: built.txId,
        txCbor: built.txCbor,
        kind: "custom",
        mutated: true,
        skipReplay: true,
        feeOverride: fee,
      });
      return `non-§5.1 field-4 envelope 0x${badEnv.toString("hex")}`;
    },
  },
  {
    name: "cbor_overwidth_or_unsorted_field_item",
    apply: async (state, _ctx, rng) => {
      const w = state.world;
      const fee = safeFeeFor(w);
      if (rng.int(2) === 0) {
        const e = takeEntry(state.freePubkey, "stride");
        const body = buildValidBodyTemplate(w, fee, {
          spendInputsPreimageCbor: CoreCodec.encodeMidgardFieldPreimage([
            e.outRef,
          ]),
          outputsPreimageCbor: CoreCodec.encodeMidgardFieldPreimage([
            makeBalancedOutput(e, w.primaryKey.addressBytes, fee),
          ]),
          requiredSignersPreimageCbor: CoreCodec.encodeMidgardFieldPreimage([
            rng.bytes(27),
          ]),
        });
        const built = signCustomBodyNativeTx({
          body,
          signers: [w.primaryKey.privateKey],
        });
        state.l2Txs.push({
          txId: built.txId,
          txCbor: built.txCbor,
          kind: "custom",
          mutated: true,
        });
        return "27-byte required_signers stride";
      }
      const a = takeEntry(state.freePubkey, "unsorted-a");
      const b = takeEntry(state.freePubkey, "unsorted-b");
      const [hi, lo] = Buffer.compare(a.outRef, b.outRef) > 0 ? [a, b] : [b, a];
      const built = makeSignedNativeTx({
        spendInputs: [hi.outRef, lo.outRef],
        outputs: [
          makeLovelaceOutput(
            w,
            entryValue(hi).lovelace + entryValue(lo).lovelace - fee,
          ),
        ],
        fee,
        signers: [w.primaryKey.privateKey],
      });
      state.l2Txs.push({
        txId: built.txId,
        txCbor: built.txCbor,
        kind: "custom",
        mutated: true,
      });
      return "descending spend_inputs order";
    },
  },
  l2Mut("cbor_undecodable_plutus_or_native_script", "pubkey", (w, e, rng) => {
    if (rng.int(2) === 0) {
      const fee = safeFeeFor(w);
      const refScript = CoreCodec.encodeMidgardVersionedScript({
        language: "PlutusV3",
        scriptBytes: Buffer.from([0x01 | (rng.int(127) << 1)]),
      });
      return [
        makePubkeyTxOn(w, e, {
          fee,
          outputs: [
            makeMultiAssetOutputCbor({
              addressBytes: w.primaryKey.addressBytes,
              lovelace: entryValue(e).lovelace - fee,
              referenceScriptCbor: refScript,
            }),
          ],
        }),
        "undecodable PlutusV3 ref script",
      ];
    }
    const bad =
      rng.int(2) === 0
        ? Buffer.from("8201410a", "hex")
        : Buffer.from("820040", "hex");
    return [
      makePubkeyTxOn(w, e, { scriptWitnesses: [bad] }),
      `malformed witness script 0x${bad.toString("hex")}`,
    ];
  }),
]);
