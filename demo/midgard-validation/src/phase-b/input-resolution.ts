import {
  type DecodedMidgardAddress,
  decodeMidgardAddressBytes,
  decodeMidgardTxOutput,
  type MidgardTxOutput,
} from "@al-ft/midgard-core/codec";

import { reject } from "../phase-a.validate-input-sets.js";
import {
  inputOrdinalOf,
  REJECT_SOURCE_KIND_REFERENCE,
  REJECT_SOURCE_KIND_SPEND,
  type RejectSubject,
} from "../reject-subject.js";
import {
  ScriptSource,
  scriptSourceFromVersionedScript,
} from "../script-source.js";
import { RejectCodes, RejectedTx } from "../types.js";
import { orderMidgardInputResolutionSchedule } from "../validation-machine/input-resolution.js";
import { CandidateNode } from "./candidate-graph.js";
import {
  ResolvedReferenceInput,
  ResolvedReferenceInputs,
} from "./script-sources.js";

export type ResolvedCandidateInputs = ResolvedReferenceInputs & {
  /** The ResolveInputs schedule the inputs were resolved in. */
  readonly schedule: ReturnType<
    typeof orderMidgardInputResolutionSchedule<string>
  >;
  /** Key hashes of key-owned spent inputs (used by draft `/tx/evaluate`). */
  readonly spentSignerHashes: ReadonlySet<string>;
  /** Whether some spent output is locked by a script. */
  readonly spendsScriptOutput: boolean;
};

/** The outrefs spent so far, as seen by one candidate: membership only. */
export type SpentOutRefs = Pick<ReadonlySet<string>, "has">;

/**
 * Resolves a candidate's spend and reference inputs in the machine's
 * ResolveInputs order: one schedule of both kinds, ascending by canonical
 * out-ref (`orderMidgardInputResolutionSchedule`, the order the trace builder
 * replays). Each node is refused at its own position: a spend already spent
 * by an accepted transaction, an absent or undecodable output, then a key
 * spend whose key did not sign. The program-material bundle is checked once
 * every input has resolved. Without `witnessKeyHashes`, spend signers are not
 * checked.
 */
type CachedDecodedInputOutput = {
  readonly output: MidgardTxOutput;
  readonly decodedAddress: DecodedMidgardAddress;
  readonly signer: string | null;
};

/**
 * Per-Buffer memoization for live UTxO outputs held in `MempoolLedgerCache`:
 * repeated reads of the same UTxO Buffer (such as shared validator reference
 * scripts or re-batched pool UTxOs) skip CBOR/datum/script/address decoding,
 * while GC automatically reclaims entries once the UTxO is evicted.
 */
const decodedInputOutputCache = new WeakMap<Buffer, CachedDecodedInputOutput>();

const decodeInputOutput = (outputBytes: Buffer): CachedDecodedInputOutput => {
  let cached = decodedInputOutputCache.get(outputBytes);
  if (cached === undefined) {
    const output = decodeMidgardTxOutput(outputBytes);
    const decodedAddress = decodeMidgardAddressBytes(output.address);
    const signer =
      decodedAddress.paymentCredential.kind === "Script"
        ? null
        : decodedAddress.paymentCredential.hash.toString("hex");
    cached = { output, decodedAddress, signer };
    decodedInputOutputCache.set(outputBytes, cached);
  }
  return cached;
};

export const resolveCandidateInputs = (
  node: CandidateNode,
  stateValue: (outRefHex: string) => Buffer | undefined,
  checks: {
    readonly spentByAccepted?: SpentOutRefs;
    readonly witnessKeyHashes?: ReadonlySet<string>;
  } = {},
): ResolvedCandidateInputs | RejectedTx => {
  const { ledgerTx } = node.candidate;
  const spent: ResolvedReferenceInput[] = [];
  const inputs: ResolvedReferenceInput[] = [];
  const scriptSources: ScriptSource[] = [];
  const spentSignerHashes = new Set<string>();
  let spendsScriptOutput = false;
  const fail = (
    code: RejectedTx["code"],
    detail: string,
    subject: RejectSubject,
  ): RejectedTx =>
    reject(ledgerTx.txId, code, detail, "resolveInputs", subject);

  const schedule = orderMidgardInputResolutionSchedule({
    spend: [...node.spentOutRefs],
    reference: [...node.referenceOutRefs],
    keyOf: (outRefHex) => Buffer.from(outRefHex, "hex"),
  });
  for (const { sourceKind, item: outRefHex } of schedule) {
    const spend = sourceKind === "spend";
    const kind = spend
      ? REJECT_SOURCE_KIND_SPEND
      : REJECT_SOURCE_KIND_REFERENCE;
    const index = () => inputOrdinalOf(ledgerTx, kind, outRefHex);
    if (spend && checks.spentByAccepted?.has(outRefHex) === true) {
      return reject(
        ledgerTx.txId,
        RejectCodes.DoubleSpend,
        outRefHex,
        "resolveInputs",
      );
    }
    const outputBytes = stateValue(outRefHex);
    if (outputBytes === undefined) {
      return fail(
        RejectCodes.InputNotFound,
        spend ? outRefHex : `reference input not found: ${outRefHex}`,
        { arm: "InputNotFound", sourceKind: kind, index: index() },
      );
    }
    let resolved: CachedDecodedInputOutput;
    try {
      resolved = decodeInputOutput(outputBytes);
    } catch (e) {
      return fail(
        RejectCodes.InvalidOutput,
        spend
          ? `failed to decode input output: ${String(e)}`
          : `failed to decode reference input output ${outRefHex}: ${String(e)}`,
        {
          arm: "InputSpentOutputNonCanonical",
          sourceKind: kind,
          index: index(),
        },
      );
    }
    const { output, decodedAddress, signer } = resolved;
    if (spend) {
      if (signer === null) {
        spendsScriptOutput = true;
      } else {
        if (
          checks.witnessKeyHashes !== undefined &&
          !checks.witnessKeyHashes.has(signer)
        ) {
          return fail(
            RejectCodes.MissingRequiredWitness,
            `missing witness for input signer ${signer} (outref ${outRefHex})`,
            { arm: "SpendInputSignerMissing", index: index() },
          );
        }
        spentSignerHashes.add(signer);
      }
      spent.push({ outRefHex, output, decodedAddress });
    } else {
      inputs.push({ outRefHex, output, decodedAddress });
    }
    if (output.script_ref !== undefined) {
      scriptSources.push(
        scriptSourceFromVersionedScript(
          output.script_ref,
          "reference",
          outRefHex,
        ),
      );
    }
  }

  return {
    spent,
    inputs,
    scriptSources,
    schedule,
    spentSignerHashes,
    spendsScriptOutput,
  };
};
