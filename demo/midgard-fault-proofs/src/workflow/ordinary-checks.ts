import {
  decodeMidgardAddressBytes,
  decodeMidgardRedeemerWitnessItem,
  decodeMidgardTxOutput,
  EMPTY_NULL_ROOT,
  locateMidgardFieldItemFault,
  MIDGARD_EMPTY_FIELD_COMMITMENT,
  MIDGARD_POSIX_TIME_NONE,
  midgardFieldCommitment,
  midgardFieldItemWidthIsLegal,
} from "@al-ft/midgard-core";
import {
  allPurposesExpectedScriptIntegrityHash,
  allPurposesFacts,
  DISTINCT_ASSET_ACCUMULATION_LIMIT_MAX_ENTRIES,
  MIDGARD_ENVELOPE_VERDICT_GRAMMATICAL,
  MIDGARD_FIELD_SHAPE_VERDICT_ADMISSIBLE,
  midgardShapeVerdictAfterWalk,
} from "@al-ft/midgard-sdk/fraud-proof";

import { directWitnessSource } from "../direct-script-derivation/sources.js";
import { outputPolicySizes } from "../distinct-asset-accumulation-limit/fold.js";
import type { TakeTransactionFields } from "../evidence/fraud-proof-evidence.js";
import { planRedeemerData } from "../redeemer-canonicity/data-plan.js";
import { plutusItemScriptDecode } from "../script-decode/item-record.js";
import type { DecodedTransactionEntry } from "../transition-trace/reconstruct.transition-trace-reconstruction.js";

/** A refusal here only selects the full ordered classifier. It never
 * classifies a transaction, attributes an evaluator failure or decides a hold. */
function requireOrdinary(value: unknown, reason: string): asserts value {
  if (!value) throw new Error("ordinary replay declined: " + reason);
}

export const openOrdinaryFields = (
  tx: DecodedTransactionEntry,
  take: TakeTransactionFields,
) => {
  const material = take(tx);
  requireOrdinary(material, "authenticated transaction opening");
  const {
    raw: { canonical, compact, fieldPreimages },
    items,
  } = material;
  const { body } = canonical;
  requireOrdinary(
    body.networkId === 0n && tx.fee === body.fee,
    "network or fee",
  );
  requireOrdinary(
    compact.validity === "TxIsValid" && tx.validity === "TxIsValid",
    "validity",
  );
  const [
    spends,
    references,
    created,
    observers,
    signers,
    mint,
    witnesses,
    vkeys,
    redeemers,
  ] = items;
  requireOrdinary(
    spends.length &&
      !references.length &&
      !observers.length &&
      !signers.length &&
      !mint.length &&
      vkeys.length &&
      witnesses.length === redeemers.length &&
      redeemers.length <= 1,
    "unsupported fields",
  );

  // The opening owns the exact nine envelopes that reconstruction walked.
  // Empty arrays are admissible in all nine positions. The strict native
  // order walk reaches field 7 here: observers, signers and mint are empty,
  // the spend stride is exact, and every output is in bounds. Native replay
  // checks the vkey wrapper, key-hash order and signature of every witness.
  for (const [i, raw] of fieldPreimages.entries()) {
    if (!items[i]!.length) continue;
    const verdict = midgardShapeVerdictAfterWalk(
      i,
      raw,
      MIDGARD_ENVELOPE_VERDICT_GRAMMATICAL,
    );
    requireOrdinary(
      verdict === MIDGARD_FIELD_SHAPE_VERDICT_ADMISSIBLE,
      "field shape",
    );
    if (i === 0)
      requireOrdinary(
        !locateMidgardFieldItemFault(i, raw),
        "spend input stride or order",
      );
    else
      requireOrdinary(
        items[i]!.every((item) => midgardFieldItemWidthIsLegal(i, item.length)),
        "item width",
      );
  }
  // Rule R-DESC keys retries by the exact admitted redeemer commitment.
  const redeemerHash = redeemers.length
    ? midgardFieldCommitment(fieldPreimages[8]!)
    : MIDGARD_EMPTY_FIELD_COMMITMENT;
  const runsPlutus = !redeemerHash.equals(MIDGARD_EMPTY_FIELD_COMMITMENT);
  requireOrdinary(
    runsPlutus === (redeemers.length === 1),
    "redeemer commitment",
  );
  return {
    body,
    spends,
    created,
    witness: witnesses.at(0),
    redeemer: redeemers.at(0),
    redeemerHash,
    runsPlutus,
  };
};

type Fields = ReturnType<typeof openOrdinaryFields>;

const scanOutput = (bytes: Buffer) => {
  const decoded = decodeMidgardTxOutput(bytes);
  const address = decodeMidgardAddressBytes(decoded.address);
  requireOrdinary(
    address.networkId === 0 &&
      !address.protected &&
      !address.stakeCredential &&
      !decoded.script_ref &&
      !decoded.datum,
    "unsupported output",
  );
  const count = outputPolicySizes(bytes).reduce((sum, n) => sum + n, 0n);
  return { credential: address.paymentCredential, count, value: decoded.value };
};

const witnessHash = (witness: Buffer) => {
  const parsed = plutusItemScriptDecode(witness);
  requireOrdinary(
    parsed?.language === 3 &&
      parsed.record.k === "decoded" &&
      parsed.record.phase2Class === 0,
    "script grammar",
  );
  const { descriptor } = directWitnessSource(witness, 0);
  requireOrdinary(
    descriptor.language_tag === 3n &&
      descriptor.script_hash === parsed.scriptHashHex,
    "versioned witness",
  );
  return descriptor.script_hash;
};

/** Bound reuse to identical bytes within this one classification. Every
 * occurrence still contributes to the balance and declared-asset fold. */
export const ordinaryInspection = (outputs: ReadonlyMap<string, Buffer>) => {
  const values = new Map<string, ReturnType<typeof scanOutput>>();
  const scripts = new Map<string, string>();
  let retained = 0;
  function read<T>(
    cache: Map<string, T>,
    bytes: Buffer,
    decode: (item: Buffer) => T,
  ): T {
    const key = bytes.toString("hex");
    const hit = cache.get(key);
    if (hit !== undefined) return hit;
    const result = decode(bytes);
    if (retained + key.length <= 4 * 1024 * 1024) {
      retained += key.length;
      cache.set(key, result);
    }
    return result;
  }
  return ({
    body,
    spends,
    created,
    witness,
    redeemer,
    redeemerHash,
  }: Fields) => {
    let rank = -1;
    let hash: string | undefined;
    let count = 0n;
    let coin = -body.fee;
    const assets = new Map<string, bigint>();
    function adjust(bytes: Buffer, sign: bigint) {
      const output = read(values, bytes, scanOutput);
      count += output.count;
      coin += sign * output.value.lovelace;
      for (const [policy, tokens] of output.value.assets) {
        for (const [name, quantity] of tokens) {
          const key = policy + ":" + name;
          assets.set(key, (assets.get(key) ?? 0n) + sign * quantity);
        }
      }
      return output.credential;
    }
    for (const [i, spend] of spends.entries()) {
      const prior = outputs.get(spend.toString("hex"));
      requireOrdinary(prior, "pre-state");
      const credential = adjust(prior, 1n);
      if (credential.kind === "Script") {
        requireOrdinary(rank < 0, "multiple purposes");
        rank = i;
        hash = credential.hash.toString("hex");
      }
    }
    for (const output of created) adjust(output, -1n);
    requireOrdinary(
      coin === 0n && [...assets.values()].every((v) => v === 0n),
      "value conservation",
    );
    // Each policy size is nonnegative. Only a dispute needs the crossing index.
    requireOrdinary(
      count <= DISTINCT_ASSET_ACCUMULATION_LIMIT_MAX_ENTRIES,
      "distinct asset limit",
    );
    if (hash === undefined) {
      requireOrdinary(
        !witness &&
          !redeemer &&
          body.scriptIntegrityHash.equals(EMPTY_NULL_ROOT),
        "unused script material",
      );
      return undefined;
    }
    requireOrdinary(
      witness && redeemer && read(scripts, witness, witnessHash) === hash,
      "script source",
    );
    requireOrdinary(
      body.auxiliaryDataHash.equals(EMPTY_NULL_ROOT) &&
        !assets.size &&
        body.validityIntervalStart === MIDGARD_POSIX_TIME_NONE &&
        body.validityIntervalEnd === MIDGARD_POSIX_TIME_NONE,
      "extended script context",
    );
    const pointer = decodeMidgardRedeemerWitnessItem(redeemer);
    requireOrdinary(planRedeemerData(redeemer)?.canonical, "redeemer grammar");
    // Spends have canonical order and are unique. The only purpose must be
    // the spend at its true rank among all inputs, including key inputs.
    requireOrdinary(
      pointer.purpose === "Spend" && pointer.index === BigInt(rank),
      "spend pointer",
    );
    const facts = allPurposesFacts([{ scriptHash: hash, languageTag: 3n }]);
    const expected = allPurposesExpectedScriptIntegrityHash(
      redeemerHash,
      facts.language_bitmap,
    );
    requireOrdinary(
      expected === body.scriptIntegrityHash.toString("hex"),
      "integrity",
    );
    return pointer.executionUnits;
  };
};
