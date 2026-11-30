import {
  type DecodedMidgardAddress,
  decodeMidgardAddressBytes,
  hashMidgardVersionedScript,
  type MidgardCredential,
  type MidgardTxOutput,
} from "@al-ft/midgard-core/codec";
import {
  type L1SlotConfig,
  l1SlotToPosixTimeMs,
} from "@al-ft/midgard-core/l1-slot-config";
import { Constr } from "@lucid-evolution/lucid";

import type { MidgardLedgerRedeemer } from "./ledger-tx/types.js";
import {
  cardanoScriptPurposeData,
  MidgardScriptPurpose,
  midgardScriptPurposeData,
} from "./midgard-redeemers.js";
import { plutusDataFromCborIterative } from "./plutus-data-iterative.decode.js";
import { encodeMidgardCekPlutusData } from "./plutus-data-iterative.encode.js";
import { txOutRefData } from "./tx-out-ref.js";
import {
  type Data,
  DataB,
  DataConstr,
  DataI,
  DataList,
  DataMap,
  type KV,
} from "./uplc-data.js";

type ResolvedInput = {
  readonly outRefHex: string;
  readonly output: MidgardTxOutput;
  readonly decodedAddress?: DecodedMidgardAddress;
};

export type ScriptContextAddressEncoding = "cardano" | "midgard";

export type ScriptMintValue = ReadonlyMap<string, ReadonlyMap<string, bigint>>;

/**
 * The context's redeemer map is in ledger order, (tag, index) ascending,
 * whatever the order of `redeemers`.
 */
export type ScriptContextView = {
  readonly txId: Buffer;
  readonly inputs: readonly ResolvedInput[];
  readonly referenceInputs: readonly ResolvedInput[];
  readonly outputs: readonly MidgardTxOutput[];
  readonly fee: bigint;
  /** The committed body interval, in L1 slots. */
  readonly validityIntervalStart?: bigint;
  readonly validityIntervalEnd?: bigint;
  /** The deployment's slot mapping, which turns the interval into POSIX time. */
  readonly l1SlotConfig: L1SlotConfig;
  readonly observers: readonly string[];
  readonly signatories: Iterable<string>;
  readonly mint: ScriptMintValue;
  readonly redeemers: readonly {
    readonly purpose: MidgardScriptPurpose;
    readonly redeemer: MidgardLedgerRedeemer;
  }[];
};

// The context is built as harmonic `Data`, never as Lucid `Data`: Lucid's
// encoder sorts every map and its decoder merges duplicate keys, while the
// fault-proof side commits datum and redeemer maps in their CBOR entry order.
// Maps built here are sorted explicitly where the context orders them.

const constr = (index: number, fields: Data[]): DataConstr =>
  new DataConstr(index, fields);
const bytes = (hex: string): DataB => new DataB(Buffer.from(hex, "hex"));
const none = (): DataConstr => constr(1, []);
const some = (value: Data): DataConstr => constr(0, [value]);
const bool = (value: boolean): DataConstr => constr(value ? 1 : 0, []);

/**
 * Converts the purpose and out-ref Data, which have no maps, from the Lucid
 * form their builders return.
 */
const fixedShapeData = (value: unknown): Data => {
  if (typeof value === "bigint") return new DataI(value);
  if (typeof value === "string") return bytes(value);
  if (Array.isArray(value)) return new DataList(value.map(fixedShapeData));
  if (value instanceof Constr)
    return constr(value.index, value.fields.map(fixedShapeData));
  throw new Error("script context purpose must be map-free Data");
};

const compareHex = (left: string, right: string): number =>
  left < right ? -1 : left > right ? 1 : 0;

const credentialData = (credential: MidgardCredential): DataConstr =>
  constr(credential.kind === "PubKey" ? 0 : 1, [
    new DataB(Uint8Array.from(credential.hash)),
  ]);

const stakingCredentialData = (
  credential: MidgardCredential | undefined,
): DataConstr =>
  credential === undefined
    ? none()
    : some(constr(0, [credentialData(credential)]));

const addressData = (
  output: MidgardTxOutput,
  encoding: ScriptContextAddressEncoding,
  decodedAddress?: DecodedMidgardAddress,
): DataConstr => {
  const decoded = decodedAddress ?? decodeMidgardAddressBytes(output.address);
  const constructor = encoding === "midgard" && decoded.protected ? 1 : 0;
  return constr(constructor, [
    credentialData(decoded.paymentCredential),
    stakingCredentialData(decoded.stakeCredential),
  ]);
};

/** Policies and asset names ordered by their bytes. */
const multiAssetPairs = (assets: ScriptMintValue): KV<Data, Data>[] =>
  [...assets.entries()]
    .sort(([left], [right]) => compareHex(left, right))
    .map(([policyId, names]) => ({
      fst: bytes(policyId),
      snd: new DataMap(
        [...names.entries()]
          .sort(([left], [right]) => compareHex(left, right))
          .map(([name, quantity]) => ({
            fst: bytes(name),
            snd: new DataI(quantity),
          })),
      ),
    }));

const valueData = (output: MidgardTxOutput): DataMap<Data, Data> => {
  const coin = output.value.lovelace;
  return new DataMap([
    ...(coin === 0n
      ? []
      : [
          {
            fst: bytes(""),
            snd: new DataMap([{ fst: bytes(""), snd: new DataI(coin) }]),
          },
        ]),
    ...multiAssetPairs(output.value.assets),
  ]);
};

const mintData = (mint: ScriptMintValue): DataMap<Data, Data> =>
  new DataMap(multiAssetPairs(mint));

const datumData = (
  output: MidgardTxOutput,
  decodedInlineDatum?: Data,
): DataConstr =>
  output.datum === undefined
    ? constr(0, [])
    : constr(2, [
        decodedInlineDatum ?? plutusDataFromCborIterative(output.datum.cbor),
      ]);

/**
 * `referenceScriptHash` names the reference script by its hash, which is all
 * a `TxOut` carries of it; when omitted it is the hash of `output.script_ref`.
 */
export const scriptContextTxOutData = (
  output: MidgardTxOutput,
  addressEncoding: ScriptContextAddressEncoding,
  referenceScriptHash: string | undefined = output.script_ref === undefined
    ? undefined
    : hashMidgardVersionedScript(output.script_ref),
  decodedAddress?: DecodedMidgardAddress,
  decodedInlineDatum?: Data,
): DataConstr =>
  constr(0, [
    addressData(output, addressEncoding, decodedAddress),
    valueData(output),
    datumData(output, decodedInlineDatum),
    referenceScriptHash === undefined
      ? none()
      : some(bytes(referenceScriptHash)),
  ]);

export const scriptContextTxInInfoData = (
  input: ResolvedInput,
  addressEncoding: ScriptContextAddressEncoding,
  decodedInlineDatum?: Data,
): DataConstr =>
  constr(0, [
    fixedShapeData(txOutRefData(input.outRefHex)),
    scriptContextTxOutData(
      input.output,
      addressEncoding,
      undefined,
      input.decodedAddress,
      decodedInlineDatum,
    ),
  ]);

/**
 * The `validRange` of a committed slot interval, as Cardano's
 * `transValidityInterval` builds it: finite bounds in POSIX milliseconds on
 * the deployment's slot mapping, an inclusive finite lower bound, a strict
 * finite upper bound, and an absent bound as `NegInf`/`PosInf`, both
 * inclusive (`PV1.from`, `PV1.always`).
 */
const validRangeData = (
  slotConfig: L1SlotConfig,
  start: bigint | undefined,
  end: bigint | undefined,
): DataConstr =>
  constr(0, [
    start === undefined
      ? constr(0, [constr(0, []), bool(true)])
      : constr(0, [
          constr(1, [new DataI(l1SlotToPosixTimeMs(slotConfig, start))]),
          bool(true),
        ]),
    end === undefined
      ? constr(0, [constr(2, []), bool(true)])
      : constr(0, [
          constr(1, [new DataI(l1SlotToPosixTimeMs(slotConfig, end))]),
          bool(false),
        ]),
  ]);

const memoDecodeData = <K>(
  map: Map<K, Data>,
  key: K,
  cbor: Uint8Array,
): Data => {
  let decoded = map.get(key);
  if (decoded === undefined) {
    decoded = plutusDataFromCborIterative(cbor);
    map.set(key, decoded);
  }
  return decoded;
};

const redeemerData = (
  redeemer: MidgardLedgerRedeemer,
  cache: CachedView,
): Data =>
  memoDecodeData(
    (cache.redeemerDataByEntry ??= new Map<MidgardLedgerRedeemer, Data>()),
    redeemer,
    redeemer.dataCbor,
  );

const decodedInputDatum = (
  cache: CachedView,
  input: ResolvedInput,
): Data | undefined => {
  const byOutRef = (cache.inlineDatumByOutRef ??= new Map<string, Data>());
  return input.output.datum === undefined
    ? undefined
    : memoDecodeData(byOutRef, input.outRefHex, input.output.datum.cbor);
};

// Cardano orders its redeemer map by (tag, index), and Midgard's redeemer
// tags follow the same order: spend, mint, reward, then receiving.
const compareRedeemerPointers = (
  left: ScriptContextView["redeemers"][number],
  right: ScriptContextView["redeemers"][number],
): number =>
  left.redeemer.tag - right.redeemer.tag ||
  (left.redeemer.index < right.redeemer.index
    ? -1
    : left.redeemer.index > right.redeemer.index
      ? 1
      : 0);

const redeemersData = (
  redeemers: ScriptContextView["redeemers"],
  purposeData: (purpose: MidgardScriptPurpose) => Constr<unknown> | undefined,
  cache: CachedView,
): DataMap<Data, Data> =>
  new DataMap(
    [...redeemers].sort(compareRedeemerPointers).flatMap((entry) => {
      const purpose = purposeData(entry.purpose);
      return purpose === undefined
        ? []
        : [
            {
              fst: fixedShapeData(purpose),
              snd: redeemerData(entry.redeemer, cache),
            },
          ];
    }),
  );

const withdrawalsData = (
  observers: ScriptContextView["observers"],
): DataMap<Data, Data> =>
  new DataMap(
    [...observers].sort().map((observer) => ({
      fst: constr(1, [bytes(observer)]),
      snd: new DataI(0n),
    })),
  );

const bytesList = (values: Iterable<string>): DataList =>
  new DataList([...values].sort().map(bytes));

const txInputsData = (
  inputs: readonly ResolvedInput[],
  encoding: ScriptContextAddressEncoding,
  cache: CachedView,
): DataList =>
  new DataList(
    inputs.map((input) =>
      scriptContextTxInInfoData(
        input,
        encoding,
        decodedInputDatum(cache, input),
      ),
    ),
  );

const baseTxInfoData = (
  view: ScriptContextView,
  purposeData: (purpose: MidgardScriptPurpose) => Constr<unknown> | undefined,
  cache: CachedView,
): DataConstr =>
  constr(0, [
    txInputsData(view.inputs, "cardano", cache),
    new DataList(
      view.referenceInputs.map((i) => scriptContextTxInInfoData(i, "cardano")),
    ),
    new DataList(view.outputs.map((o) => scriptContextTxOutData(o, "cardano"))),
    new DataI(view.fee),
    mintData(view.mint),
    new DataList([]),
    withdrawalsData(view.observers),
    validRangeData(
      view.l1SlotConfig,
      view.validityIntervalStart,
      view.validityIntervalEnd,
    ),
    bytesList(view.signatories),
    redeemersData(view.redeemers, purposeData, cache),
    new DataMap([]),
    new DataB(Uint8Array.from(view.txId)),
    new DataMap([]),
    new DataList([]),
    none(),
    none(),
  ]);

// `ScriptContext` is `Constr 0 [txInfo, redeemer, scriptInfo]`. In canonical
// CEK CBOR, Constr 0 is `0xd8 0x79 0x9f <f0> <f1> <f2> 0xff`. Memoizing the
// encoded `txInfo` and decoded datums/redeemers per immutable view avoids
// redundant work across multi-redeemer txs with identical CBOR output.
const SCRIPT_CONTEXT_OPEN = Buffer.from([0xd8, 0x79, 0x9f]);
const SCRIPT_CONTEXT_CLOSE = Buffer.from([0xff]);

type CachedView = {
  plutusV3TxInfoCbor?: Buffer;
  midgardTxInfoCbor?: Buffer;
  inlineDatumByOutRef?: Map<string, Data>;
  redeemerDataByEntry?: Map<MidgardLedgerRedeemer, Data>;
};

const cachedViews = new WeakMap<ScriptContextView, CachedView>();
const getViewCache = (view: ScriptContextView): CachedView => {
  let entry = cachedViews.get(view);
  if (entry === undefined) cachedViews.set(view, (entry = {}));
  return entry;
};

const spendDatumData = (
  view: ScriptContextView,
  purpose: Extract<MidgardScriptPurpose, { readonly kind: "spend" }>,
): DataConstr => {
  const cache = getViewCache(view);
  if (cache.inlineDatumByOutRef === undefined) {
    cache.inlineDatumByOutRef = new Map();
    for (const input of view.inputs) decodedInputDatum(cache, input);
  }
  const decoded = cache.inlineDatumByOutRef.get(purpose.outRefHex);
  return decoded === undefined ? none() : some(decoded);
};

const cardanoScriptInfoData = (
  view: ScriptContextView,
  purpose: MidgardScriptPurpose,
): DataConstr => {
  switch (purpose.kind) {
    case "mint":
      return constr(0, [bytes(purpose.policyId)]);
    case "spend":
      return constr(1, [
        fixedShapeData(txOutRefData(purpose.outRefHex)),
        spendDatumData(view, purpose),
      ]);
    case "observe":
      return constr(2, [constr(1, [bytes(purpose.scriptHash)])]);
    case "receive":
      throw new Error("Receiving scripts require MidgardV1 context");
  }
};

const cardanoScriptPurposeDataOrUndefined = (
  purpose: MidgardScriptPurpose,
): Constr<unknown> | undefined =>
  purpose.kind === "receive" ? undefined : cardanoScriptPurposeData(purpose);

export const buildPlutusV3ScriptContext = (
  view: ScriptContextView,
  purpose: MidgardScriptPurpose,
  redeemer: MidgardLedgerRedeemer,
): DataConstr => {
  const cache = getViewCache(view);
  return constr(0, [
    baseTxInfoData(view, cardanoScriptPurposeDataOrUndefined, cache),
    redeemerData(redeemer, cache),
    cardanoScriptInfoData(view, purpose),
  ]);
};

const midgardTxInfoData = (
  view: ScriptContextView,
  cache: CachedView,
): DataConstr =>
  constr(0, [
    txInputsData(view.inputs, "midgard", cache),
    new DataList(
      view.referenceInputs.map((i) => scriptContextTxInInfoData(i, "midgard")),
    ),
    new DataList(view.outputs.map((o) => scriptContextTxOutData(o, "midgard"))),
    new DataI(view.fee),
    validRangeData(
      view.l1SlotConfig,
      view.validityIntervalStart,
      view.validityIntervalEnd,
    ),
    bytesList(view.observers),
    bytesList(view.signatories),
    mintData(view.mint),
    redeemersData(view.redeemers, midgardScriptPurposeData, cache),
    new DataB(Uint8Array.from(view.txId)),
  ]);

export const buildMidgardScriptContext = (
  view: ScriptContextView,
  purpose: MidgardScriptPurpose,
  redeemer: MidgardLedgerRedeemer,
): DataConstr => {
  const cache = getViewCache(view);
  return constr(0, [
    midgardTxInfoData(view, cache),
    redeemerData(redeemer, cache),
    fixedShapeData(midgardScriptPurposeData(purpose)),
  ]);
};

const encodeScriptContextCbor = (
  view: ScriptContextView,
  encoding: ScriptContextAddressEncoding,
  purpose: MidgardScriptPurpose,
  redeemer: MidgardLedgerRedeemer,
): Buffer => {
  const cache = getViewCache(view);
  const txInfoCbor =
    encoding === "cardano"
      ? (cache.plutusV3TxInfoCbor ??= encodeMidgardCekPlutusData(
          baseTxInfoData(view, cardanoScriptPurposeDataOrUndefined, cache),
        ))
      : (cache.midgardTxInfoCbor ??= encodeMidgardCekPlutusData(
          midgardTxInfoData(view, cache),
        ));
  const scriptInfo =
    encoding === "cardano"
      ? cardanoScriptInfoData(view, purpose)
      : fixedShapeData(midgardScriptPurposeData(purpose));
  return Buffer.concat([
    SCRIPT_CONTEXT_OPEN,
    txInfoCbor,
    encodeMidgardCekPlutusData(redeemerData(redeemer, cache)),
    encodeMidgardCekPlutusData(scriptInfo),
    SCRIPT_CONTEXT_CLOSE,
  ]);
};

export const encodePlutusV3ScriptContextCbor = (
  view: ScriptContextView,
  purpose: MidgardScriptPurpose,
  redeemer: MidgardLedgerRedeemer,
): Buffer => encodeScriptContextCbor(view, "cardano", purpose, redeemer);

export const encodeMidgardScriptContextCbor = (
  view: ScriptContextView,
  purpose: MidgardScriptPurpose,
  redeemer: MidgardLedgerRedeemer,
): Buffer => encodeScriptContextCbor(view, "midgard", purpose, redeemer);
