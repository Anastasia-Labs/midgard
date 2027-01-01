import {
  type ScriptDecodeRecord,
  scriptDecodeScriptHash,
} from "@al-ft/midgard-validation/script-decode.step";
import {
  nextScriptDecodeChainedWalk,
  scriptDecodeRecordOfScript,
  scriptDecodeWalkRecord,
  startScriptDecodeWalk,
} from "@al-ft/midgard-validation/script-decode.step-walk";
import {
  Emulator,
  generateEmulatorAccount,
  Lucid,
  type LucidEvolution,
  paymentCredentialOf,
  type UTxO,
} from "@lucid-evolution/lucid";
import { beforeAll, describe, expect, it } from "vitest";

import { proofMaterialsAddress } from "../src/funding/proof-materials-address.js";
import {
  SCRIPT_DECODE_CLOSE_REDEEMER,
  scriptDecodeRecordDatum,
  scriptDecodeRunDatum,
} from "../src/script-decode/data.js";
import {
  findScriptDecodeRecord,
  recordScriptDecode,
} from "../src/script-decode/record.js";
import { stageScriptDecodeBytes } from "../src/script-decode/stage.js";
import {
  bindScriptDecodeRun,
  buildScriptDecodeWalk,
  buildScriptDecodeWalkTx,
  finishScriptDecodeRun,
  type ScriptDecodeDeployment,
  scriptDecodeStagingDatums,
  scriptDecodeWalkStakes,
} from "../src/script-decode/submit.js";
import { expectOnchainRefusal } from "./support/emulator/expect-onchain-refusal.js";
import { EMULATOR_PROTOCOL_PARAMETERS } from "./support/emulator/protocol-parameters.js";
import { injectScriptDecodeDeployment } from "./support/script-decode-emulator.js";
import { WALK_SHAPES } from "./support/script-decode-walk-shapes.js";

// PlutusV3 script bytes: the flat program 1.1.0 `(con unit ())`, which
// decodes, and four bytes that are not a program (refused with class 3).
const decodable = Buffer.from("450101004981", "hex");
const undecodable = Buffer.from("4401020304", "hex");
const PLUTUS_V3 = 3;

const hashHex = (bytes: Uint8Array) =>
  scriptDecodeScriptHash(PLUTUS_V3, bytes).toString("hex");

describe("script-decode record builders", () => {
  let lucid: LucidEvolution;
  let deployment: ScriptDecodeDeployment;

  beforeAll(async () => {
    const account = generateEmulatorAccount({ lovelace: 5_000_000_000n });
    const emulator = new Emulator([account], EMULATOR_PROTOCOL_PARAMETERS);
    deployment = injectScriptDecodeDeployment(emulator);
    lucid = await Lucid(emulator, "Custom");
    lucid.selectWallet.fromSeed(account.seedPhrase);
  });

  it("records a decodable script once and finds it afterwards", async () => {
    const first = await recordScriptDecode({
      lucid,
      deployment,
      language: PLUTUS_V3,
      scriptBytes: decodable,
    });
    expect(first.record).toMatchObject({ k: "decoded", phase2Class: 0 });
    expect(first.walks.length).toBeGreaterThan(0);
    expect(first.recordUtxo.datum).toBe(
      scriptDecodeRecordDatum(first.record as ScriptDecodeRecord),
    );
    expect(first.recordUtxo.address).toBe(
      deployment.validator.spendingScriptAddress,
    );
    expect(
      await findScriptDecodeRecord({
        lucid,
        deployment,
        scriptHashHex: hashHex(decodable),
      }),
    ).toEqual(first.recordUtxo);
    const again = await recordScriptDecode({
      lucid,
      deployment,
      language: PLUTUS_V3,
      scriptBytes: decodable,
    });
    expect(again.walks).toEqual([]);
    expect(again.recordUtxo).toEqual(first.recordUtxo);
    await expectOnchainRefusal(() =>
      lucid
        .newTx()
        .collectFrom([first.recordUtxo], SCRIPT_DECODE_CLOSE_REDEEMER)
        .readFrom([deployment.reference])
        .complete({ localUPLCEval: true }),
    );
  }, 300_000);

  it("refuses a forged run, Walk, or record and accepts the honest one", async () => {
    const scriptHashHex = hashHex(undecodable);
    const staging = await stageScriptDecodeBytes({
      lucid,
      scriptBytes: undecodable,
    });
    const start = startScriptDecodeWalk(PLUTUS_V3, undecodable);
    const bind = (initialRun: typeof start.run) =>
      bindScriptDecodeRun({
        lucid,
        deployment,
        language: PLUTUS_V3,
        scriptHashHex,
        initialRun,
        staging,
      });
    await expectOnchainRefusal(() =>
      bind(startScriptDecodeWalk(PLUTUS_V3, decodable).run),
    );
    let runUtxo: UTxO = await bind(start.run);

    let cursor = start;
    let forgedOnce = false;
    while (scriptDecodeWalkRecord(cursor) === undefined) {
      const honest = nextScriptDecodeChainedWalk(cursor, 1);
      if (!forgedOnce) {
        // A successor two ticks on, claimed by a one-tick Walk.
        const further = nextScriptDecodeChainedWalk(cursor, 2).walk.after;
        expect(scriptDecodeRunDatum(further)).not.toBe(
          scriptDecodeRunDatum(honest.walk.after),
        );
        await expectOnchainRefusal(() =>
          buildScriptDecodeWalkTx({
            lucid,
            deployment,
            scriptHashHex,
            runUtxo,
            staging,
            after: further,
            stakes: scriptDecodeWalkStakes(deployment, runUtxo, honest.walk),
          }),
        );
        forgedOnce = true;
      }
      runUtxo = await (
        await buildScriptDecodeWalk({
          lucid,
          deployment,
          scriptHashHex,
          runUtxo,
          staging,
          walk: honest.walk,
        })
      ).submit();
      cursor = honest.next;
    }

    const record = scriptDecodeWalkRecord(cursor);
    expect(record).toEqual(scriptDecodeRecordOfScript(PLUTUS_V3, undecodable));
    if (record?.k !== "refused") throw new Error("expected a refused record");
    expect(record.class).toBe(3);
    const finish = (claimed: ScriptDecodeRecord) =>
      finishScriptDecodeRun({
        lucid,
        deployment,
        scriptHashHex,
        runUtxo,
        record: claimed,
      });
    await expectOnchainRefusal(() => finish({ ...record, class: 2 }));
    const recordUtxo = await finish(record);
    expect(recordUtxo.datum).toBe(scriptDecodeRecordDatum(record));
  }, 300_000);

  it("takes the 283rd tick into the fold on the third Walk of an 836-item Data list", async () => {
    const scriptBytes = WALK_SHAPES["Data list of I 0"](836);
    const recorded = await recordScriptDecode({
      lucid,
      deployment,
      language: PLUTUS_V3,
      scriptBytes,
    });
    expect(recorded.walks.slice(0, 3).map(({ fuel }) => fuel)).toEqual([
      280, 282, 283,
    ]);
    expect(recorded.record).toEqual(
      scriptDecodeRecordOfScript(PLUTUS_V3, scriptBytes),
    );
  }, 300_000);

  it("fits Data nested arrays(950) within 9 Walks without leaving budget unused", async () => {
    const scriptBytes = WALK_SHAPES["Data nested arrays"](950);
    const recorded = await recordScriptDecode({
      lucid,
      deployment,
      language: PLUTUS_V3,
      scriptBytes,
      maxWalks: 9,
    });
    expect(recorded.record).toEqual(
      scriptDecodeRecordOfScript(PLUTUS_V3, scriptBytes),
    );
    expect(recorded.walks[2]?.fuel).toBe(318);
  }, 300_000);
});

describe("script-decode record builders on a wallet holding a token", () => {
  it("fund from plain-ADA coins only, leaving a larger coin holding a token unspent", async () => {
    const tokenUnit = `${"aa".repeat(28)}746f6b656e`;
    const account = generateEmulatorAccount({
      lovelace: 5_000_000_000n,
      [tokenUnit]: 1n,
    });
    const emulator = new Emulator([account], EMULATOR_PROTOCOL_PARAMETERS);
    const tokenDeployment = injectScriptDecodeDeployment(emulator);
    const wallet = await Lucid(emulator, "Custom");
    wallet.selectWallet.fromSeed(account.seedPhrase);
    // One plain coin, and the rest of the ada in the coin holding the token.
    const split = await (
      await (
        await wallet
          .newTx()
          .pay.ToAddress(account.address, { lovelace: 200_000_000n })
          .complete()
      ).sign
        .withWallet()
        .complete()
    ).submit();
    await wallet.awaitTx(split);
    const tokenCoin = (await wallet.wallet().getUtxos()).find(
      (utxo) => (utxo.assets[tokenUnit] ?? 0n) > 0n,
    )!;
    expect(tokenCoin.assets.lovelace).toBeGreaterThan(200_000_000n);

    const recorded = await recordScriptDecode({
      lucid: wallet,
      deployment: tokenDeployment,
      language: PLUTUS_V3,
      scriptBytes: decodable,
    });
    expect(recorded.record).toMatchObject({ k: "decoded" });
    expect(await emulator.getUtxosByOutRef([tokenCoin])).toEqual([tokenCoin]);
  }, 300_000);
});

describe("script-decode record builders beside a staged chunk", () => {
  it("fund from the wallet's coins only, leaving a larger staged chunk at the proof-materials address unspent", async () => {
    const account = generateEmulatorAccount({ lovelace: 5_000_000_000n });
    const emulator = new Emulator([account], EMULATOR_PROTOCOL_PARAMETERS);
    const chunkDeployment = injectScriptDecodeDeployment(emulator);
    const wallet = await Lucid(emulator, "Custom");
    wallet.selectWallet.fromSeed(account.seedPhrase);
    // A chunk staged at the key's proof-materials address under its inline
    // datum, holding most of the ada, beside one plain coin of the wallet.
    const [chunkDatum] = scriptDecodeStagingDatums(undecodable);
    const materials = proofMaterialsAddress(
      "Custom",
      paymentCredentialOf(account.address).hash,
    );
    const stage = await (
      await (
        await wallet
          .newTx()
          .pay.ToAddressWithData(
            materials,
            { kind: "inline", value: chunkDatum! },
            { lovelace: 4_000_000_000n },
          )
          .complete()
      ).sign
        .withWallet()
        .complete()
    ).submit();
    await wallet.awaitTx(stage);
    const chunk = (await wallet.utxosAt(materials)).find(
      (utxo) => utxo.datum === chunkDatum,
    )!;
    expect(chunk.assets.lovelace).toBe(4_000_000_000n);

    const recorded = await recordScriptDecode({
      lucid: wallet,
      deployment: chunkDeployment,
      language: PLUTUS_V3,
      scriptBytes: decodable,
    });
    expect(recorded.record).toMatchObject({ k: "decoded" });
    expect(await emulator.getUtxosByOutRef([chunk])).toEqual([chunk]);
  }, 300_000);
});
