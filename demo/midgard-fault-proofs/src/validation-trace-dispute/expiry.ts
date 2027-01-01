/** The expiry of a validation case thread, before completion: past
 * `started_at + D_case` its case can no longer take it, so its holder
 * releases it to the thread-expiry withdrawal, the case policy burns its
 * token, and its value goes to its defender's key address tagged with the
 * thread's out-ref. No case input takes part. Every script runs from its
 * published reference. Expiry is supported from every post-Defend holder:
 * `game`, `timeout`, `boundary`, `award`, and any one-step `resolution` /
 * staging / context / CEK holder. */
import { MIDGARD_VALIDATION_DISPUTE_MAX_DURATION_MS } from "@al-ft/midgard-core";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import {
  Constr,
  credentialToAddress,
  credentialToRewardAddress,
  Data,
  type LucidEvolution,
  type Network,
  type RedeemerContext,
  type TxBuilder,
  type UTxO,
} from "@lucid-evolution/lucid";

/** The validators a thread can expire from. `"resolution"` covers all 209
 * one-step prepare/semantic/staging/context/CEK spend holders whose `rTag == 0`
 * arm releases directly to `expiry_header.thread_expiry_v1`. */
export type ValidationTraceExpiryHolder =
  | "game"
  | "timeout"
  | "boundary"
  | "award"
  | "resolution";

/**
 * The spend redeemer with which `holder` releases `thread`, the input at
 * `inputIndex`, in the expiry whose context is `ctx`. Direct-expiry holders
 * (`game`, `timeout`, `boundary`, `award`) check `pholderReleasesToExpiry`
 * before inspecting their redeemer; all 209 `"resolution"` holders dispatch
 * `rTag == 0` (`Constr 0 []`) to `pholderReleasesToExpiryUnpacked`.
 */
const releaseRedeemer = (
  holder: ValidationTraceExpiryHolder,
  ctx: RedeemerContext,
  thread: UTxO,
  threadPolicyId: string,
): string => {
  if (holder === "resolution") return Data.to(new Constr(0, []));
  if (holder === "award")
    return Data.to("SpendReceipt", SDKDa.ValidationAwardSpendRedeemer);
  const inputIndex = SDK.requireInputIndex(ctx, thread, "thread");
  const cancel = {
    Cancel: {
      input_index: inputIndex,
      computation_thread_mint_redeemer_index: SDK.requireMintRedeemerIndex(
        ctx,
        threadPolicyId,
        "thread token burn",
      ),
    },
  };
  switch (holder) {
    case "game":
      return Data.to(cancel, SDKDa.ValidationGameSpendRedeemer);
    case "boundary":
      return Data.to(cancel, SDKDa.ValidationBoundarySpendRedeemer);
    case "timeout":
      // The timeout validator's one redeemer; no case input takes part.
      return Data.to(
        { input_index: inputIndex, case_input_index: inputIndex },
        SDKDa.ValidationTimeoutSpendRedeemer,
      );
  }
};

/**
 * The `ThreadExpiryHeaderV1` (field 2) of a 3-field post-Defend validation-trace
 * thread datum `StepDatum { fraud_prover, data, expiry_header }`
 * (`Expiry.hs` `pthreadHeaderOf`). Works for every holder and for both
 * `Some(state)` and `None`.
 */
export const validationTraceThreadHeader = (
  datum: string,
): SDKDa.ThreadExpiryHeader => {
  const step = Data.from(datum);
  if (!(step instanceof Constr) || step.fields.length !== 3)
    throw new Error("validation-trace expiry: not a thread holder datum");
  const header = step.fields[2];
  if (header === undefined)
    throw new Error("validation-trace expiry: the datum has no expiry header");
  try {
    return Data.castFrom(header, SDKDa.ThreadExpiryHeader);
  } catch {
    throw new Error("validation-trace expiry: the datum has no expiry header");
  }
};

/** The first instant a thread with `header` may expire at: a lower bound
 * past `started_at + D_case`. */
export const validationTraceThreadExpiresAfterMs = (
  header: Pick<SDKDa.ThreadHeader, "started_at">,
): number =>
  Number(header.started_at) + MIDGARD_VALIDATION_DISPUTE_MAX_DURATION_MS;

/**
 * The expiry of `thread`, holding `threadUnit` at `holder`, before
 * completion. Its defender's key address receives the thread's value less
 * `fee` (with the thread token burned) under the inline datum of the
 * thread's out-ref. The thread is the only input, so it pays `fee`, up to
 * the per-move cap; with `fee` 0 the wallet's coin selection pays.
 */
export const buildValidationTraceThreadExpiry = ({
  lucid,
  network,
  holder,
  thread,
  threadUnit,
  caseConfig,
  references,
  threadExpiryScriptHash,
  fee,
  validFrom,
  validTo,
}: {
  readonly lucid: LucidEvolution;
  readonly network: Network;
  readonly holder: ValidationTraceExpiryHolder;
  readonly thread: UTxO;
  readonly threadUnit: string;
  readonly caseConfig: UTxO;
  /** The published references of the holder, the case policy and the
   * thread-expiry withdrawal. */
  readonly references: Readonly<{
    holder: UTxO;
    case: UTxO;
    threadExpiry: UTxO;
  }>;
  readonly threadExpiryScriptHash: string;
  /** What the thread pays for the expiry. */
  readonly fee: bigint;
  readonly validFrom: number;
  readonly validTo: number;
}): TxBuilder => {
  if (typeof thread.datum !== "string")
    throw new Error("validation-trace expiry: the thread has no inline datum");
  const header = validationTraceThreadHeader(thread.datum);
  const { [threadUnit]: _burned, ...kept } = thread.assets;
  return lucid
    .newTx()
    .collectFrom([thread], (ctx: RedeemerContext) =>
      releaseRedeemer(holder, ctx, thread, threadUnit.slice(0, 56)),
    )
    .withdraw(
      credentialToRewardAddress(network, {
        type: "Script",
        hash: threadExpiryScriptHash,
      }),
      0n,
      Data.void(),
    )
    .mintAssets(
      { [threadUnit]: -1n },
      Data.to("BurnThreadToken", SDKDa.CaseRedeemer),
    )
    .readFrom([
      caseConfig,
      references.case,
      references.threadExpiry,
      references.holder,
    ])
    .pay.ToAddressWithData(
      credentialToAddress(network, { type: "Key", hash: header.defender_vkh }),
      {
        kind: "inline",
        value: Data.to(
          new Constr(0, [thread.txHash, BigInt(thread.outputIndex)]),
        ),
      },
      { ...kept, lovelace: (thread.assets.lovelace ?? 0n) - fee },
    )
    .validFrom(validFrom)
    .validTo(validTo);
};
