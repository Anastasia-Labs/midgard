import {
  ledgerEd25519SignatureReady,
  ledgerSignatureVerifierUnavailable,
  type LedgerSignatureVerifierUnavailableError,
} from "@al-ft/midgard-core";
import { assetUnitFromParts } from "@al-ft/midgard-core/assets";
import {
  decodeMidgardAddressText,
  decodeMidgardSpendInputItem,
  decodeMidgardTxOutput,
  encodeMidgardAddressText,
  encodeMidgardSpendInputItem,
  midgardCardanoValueCborLength,
  type MidgardValue,
} from "@al-ft/midgard-core/codec";
import {
  aikenSerialisedPlutusDataCborPreservingMapOrder,
  plutusConstrFieldCbor,
  replacePlutusConstrFieldCbor,
} from "@al-ft/midgard-core/plutus-data-cbor";
import { Data as LucidData } from "@lucid-evolution/lucid";
import { Data as EffectData, Effect } from "effect";

import { Value } from "./common.js";
import { WITHDRAWAL_MISTAG_MAXIMUM_ASSET_COUNT } from "./fraud-proof/withdrawal-mistag.js";
import { withdrawalMistagPayable } from "./fraud-proof/withdrawal-payability.js";
import { WithdrawalInfo, WithdrawalValidity } from "./ledger-state.js";
import { verifyWithdrawalSignatureCbor } from "./withdrawal-signature.js";
import {
  withdrawalLedgerAssetCount,
  withdrawalValueMatchesLedgerOutput,
} from "./withdrawal-value.js";

/** A deterministic computation over caller-authenticated event and selected-base ledger bytes.
 * Callers must bind the projected owner/value to the originating event. This
 * function neither authenticates provenance nor reads a provider or database.
 */
export type WithdrawalLedgerClassificationInput = Readonly<{
  l2Owner: string;
  l2ValueCbor: string;
  eventInfoCbor: string;
  ledgerOutRef: Buffer;
  ledgerOutput: Buffer | null;
}>;

export type WithdrawalLedgerClassification = Readonly<{
  validity: Extract<WithdrawalValidity, string>;
  validityDetail: unknown;
  settlementEventInfo: Buffer;
  shouldDeleteLedgerUtxo: boolean;
}>;

export class WithdrawalValidationError extends EffectData.TaggedError(
  "WithdrawalValidationError",
)<{ readonly message: string; readonly cause: unknown }> {}

const decodeWithdrawalInfo = (
  input: WithdrawalLedgerClassificationInput,
): Effect.Effect<WithdrawalInfo, WithdrawalValidationError, never> =>
  Effect.try({
    try: () =>
      LucidData.from(input.eventInfoCbor, WithdrawalInfo) as WithdrawalInfo,
    catch: (cause) =>
      new WithdrawalValidationError({
        message: "Failed to decode withdrawal event info",
        cause,
      }),
  });

const encodeWithdrawalSettlementInfo = (
  input: WithdrawalLedgerClassificationInput,
  validity: WithdrawalLedgerClassification["validity"],
): Effect.Effect<Buffer, WithdrawalValidationError, never> =>
  Effect.gen(function* () {
    yield* decodeWithdrawalInfo(input);
    return yield* Effect.try({
      try: () =>
        Buffer.from(
          aikenSerialisedPlutusDataCborPreservingMapOrder(
            replacePlutusConstrFieldCbor(
              input.eventInfoCbor,
              [2],
              LucidData.to(validity, WithdrawalValidity),
            ),
          ),
          "hex",
        ),
      catch: (cause) =>
        new WithdrawalValidationError({
          message: "Failed to encode withdrawal settlement event info",
          cause,
        }),
    });
  });

const decodeLedgerOutput = ({
  outRef,
  output,
}: {
  readonly outRef: Buffer;
  readonly output: Buffer;
}): Effect.Effect<
  { readonly address: string; readonly value: MidgardValue },
  WithdrawalValidationError,
  never
> =>
  Effect.try({
    try: () => {
      // Ledger out-refs are the §5.3 field-0/1 item form — 38 bytes,
      // `82 ‖ 58 20 tx_id(32) ‖ 19 index_be16` — matching on-chain
      // `ledger_outref_key`, not CML's minimal-index `TransactionInput` CBOR.
      decodeMidgardSpendInputItem(outRef);
      const decodedOutput = decodeMidgardTxOutput(output);
      return {
        address: encodeMidgardAddressText(decodedOutput.address),
        value: decodedOutput.value,
      };
    },
    catch: (cause) =>
      new WithdrawalValidationError({
        message: "Failed to decode ledger UTxO for withdrawal classification",
        cause,
      }),
  });

/** The ledger output's assets by unit, for the mismatch detail. */
const assetQuantities = (value: MidgardValue): Record<string, string> =>
  Object.fromEntries([
    ...(value.lovelace === 0n
      ? []
      : [[assetUnitFromParts("", ""), value.lovelace.toString()]]),
    ...[...value.assets.entries()].flatMap(([policy, assets]) =>
      [...assets.entries()].map(([name, quantity]) => [
        assetUnitFromParts(policy, name),
        quantity.toString(),
      ]),
    ),
  ]);

type WithdrawalVerdict = Pick<
  WithdrawalLedgerClassification,
  "validity" | "validityDetail"
>;

/** Judges an order. The caller has awaited `ledgerEd25519SignatureReady()`. */
const judgeWithdrawal = (
  input: WithdrawalLedgerClassificationInput,
): Effect.Effect<
  WithdrawalVerdict,
  WithdrawalValidationError | LedgerSignatureVerifierUnavailableError,
  never
> =>
  Effect.gen(function* () {
    const { ledgerOutRef, ledgerOutput } = input;
    let validity: WithdrawalLedgerClassification["validity"];
    let validityDetail: unknown = {};

    if (ledgerOutput === null) {
      validity = "NonExistentWithdrawalUtxo";
    } else {
      const ledger = yield* decodeLedgerOutput({
        outRef: ledgerOutRef,
        output: ledgerOutput,
      });
      const paymentCredential = decodeMidgardAddressText(
        ledger.address,
      ).paymentCredential;
      if (paymentCredential.hash.toString("hex") !== input.l2Owner) {
        validity = "IncorrectWithdrawalOwner";
      } else {
        const requestedValue = yield* Effect.try({
          try: () => LucidData.from(input.l2ValueCbor, Value) as Value,
          catch: (cause) =>
            new WithdrawalValidationError({
              message: "Failed to decode withdrawal l2_value",
              cause,
            }),
        });
        // The chain's rule (withdrawal-mistag step-03): decoded values
        // compared as sets, and lovelace excluded from the asset count.
        if (!withdrawalValueMatchesLedgerOutput(requestedValue, ledger.value)) {
          validity = "IncorrectWithdrawalValue";
          validityDetail = {
            requested_value_cbor: input.l2ValueCbor,
            actual_assets: assetQuantities(ledger.value),
          };
        } else if (
          withdrawalLedgerAssetCount(ledger.value) >
          WITHDRAWAL_MISTAG_MAXIMUM_ASSET_COUNT
        ) {
          validity = "TooManyTokensInWithdrawal";
        } else {
          const withdrawalInfo = yield* decodeWithdrawalInfo(input);
          const bodyCbor = plutusConstrFieldCbor(input.eventInfoCbor, [0]);
          // The check refuses by its answer; anything it raises is the
          // verifier's fault in this process.
          const verification = yield* Effect.try({
            try: () =>
              verifyWithdrawalSignatureCbor(
                bodyCbor,
                withdrawalInfo.signature,
                input.l2Owner,
              ),
            catch: ledgerSignatureVerifierUnavailable,
          });
          if (!verification.valid) {
            validity = "IncorrectWithdrawalSignature";
            validityDetail = {
              reason: verification.reason,
              ...(verification.publicKeyHash === undefined
                ? {}
                : { public_key_hash: verification.publicKeyHash }),
            };
          } else {
            // The chain's rule (withdrawal-mistag step-04): the value fits
            // one L1 output and meets that output's min-ADA.
            const cardanoValueSize = BigInt(
              midgardCardanoValueCborLength(ledger.value),
            );
            const payable = yield* Effect.try({
              try: () =>
                withdrawalMistagPayable({
                  bodyCbor: plutusConstrFieldCbor(input.eventInfoCbor, [0]),
                  lovelace: ledger.value.lovelace,
                  cardanoValueSize,
                }),
              catch: (cause) =>
                new WithdrawalValidationError({
                  message: "Failed to read the withdrawal payout target",
                  cause,
                }),
            });
            if (payable) {
              validity = "WithdrawalIsValid";
            } else {
              validity = "UnpayableWithdrawalValue";
              validityDetail = {
                cardano_value_size: cardanoValueSize.toString(),
                lovelace: ledger.value.lovelace.toString(),
              };
            }
          }
        }
      }
    }

    return { validity, validityDetail };
  });

/**
 * An asynchronous entry point: it waits for the ledger's verifier first. A
 * fault of the verifier (libsodium not initialising, or raising) fails with
 * `LedgerSignatureVerifierUnavailableError`, a fault of this process and
 * never a classification of the withdrawal.
 */
export const classifyWithdrawalFromLedger = (
  input: WithdrawalLedgerClassificationInput,
): Effect.Effect<
  WithdrawalLedgerClassification,
  WithdrawalValidationError | LedgerSignatureVerifierUnavailableError,
  never
> =>
  Effect.gen(function* () {
    yield* Effect.tryPromise({
      try: () => ledgerEd25519SignatureReady(),
      catch: ledgerSignatureVerifierUnavailable,
    });
    const { validity, validityDetail } = yield* judgeWithdrawal(input);
    const settlementEventInfo = yield* encodeWithdrawalSettlementInfo(
      input,
      validity,
    );
    return {
      validity,
      validityDetail,
      settlementEventInfo,
      shouldDeleteLedgerUtxo: validity === "WithdrawalIsValid",
    };
  });

/**
 * An order as the classifier reads it, from the event information's CBOR.
 * Throws on information that names no L2 output.
 */
export const withdrawalOrderOfEventInfo = (
  eventInfoCbor: string,
): Omit<WithdrawalLedgerClassificationInput, "ledgerOutput"> => {
  const { body } = LucidData.from(eventInfoCbor, WithdrawalInfo);
  return {
    l2Owner: body.l2_owner,
    l2ValueCbor: plutusConstrFieldCbor(eventInfoCbor, [0, 2]),
    eventInfoCbor,
    ledgerOutRef: encodeMidgardSpendInputItem({
      txId: Buffer.from(body.l2_outref.transactionId, "hex"),
      outputIndex: Number(body.l2_outref.outputIndex),
    }),
  };
};

/** An order no block has decided, with its verdict on the output it was last judged against. */
export type PendingWithdrawal = {
  readonly order: ReturnType<typeof withdrawalOrderOfEventInfo>;
  verdict?: { readonly output: Buffer; readonly reserves: boolean };
};

export type WithdrawalReservations = {
  /** How many outrefs the orders name. */
  readonly size: number;
  /** Whether an order would really take `output`, held at `outRefHex`. */
  readonly reserves: (outRefHex: string, output: Buffer) => boolean;
};

/**
 * The outputs `pending` withdrawals hold back from other spends. Anyone can
 * post an order naming anyone's output, so an order holds back only what the
 * classifier would pay out. Each order is judged once per output, however
 * often that output is spent or listed; `isPending` is asked every time. A
 * `null` is an order that cannot be read, which takes no output.
 *
 * Synchronous: the caller has awaited `ledgerEd25519SignatureReady()`.
 */
export const withdrawalReservations = <Order extends PendingWithdrawal>(
  pending: Iterable<Order | null>,
  isPending: (withdrawal: Order) => boolean = () => true,
): WithdrawalReservations => {
  const byOutRef = new Map<string, Order[]>();
  for (const withdrawal of pending) {
    if (withdrawal === null) continue;
    const outRefHex = withdrawal.order.ledgerOutRef.toString("hex");
    const named = byOutRef.get(outRefHex);
    if (named === undefined) byOutRef.set(outRefHex, [withdrawal]);
    else named.push(withdrawal);
  }
  return {
    size: byOutRef.size,
    reserves: (outRefHex, output) =>
      byOutRef.get(outRefHex)?.some((withdrawal) => {
        // An L1 rollback can put another output at a deposit's outref.
        if (withdrawal.verdict?.output.equals(output) !== true)
          withdrawal.verdict = {
            output,
            reserves: takesOutput({
              ...withdrawal.order,
              ledgerOutput: output,
            }),
          };
        return withdrawal.verdict.reserves && isPending(withdrawal);
      }) ?? false,
  };
};

/** Throws only on a fault of the verifier. */
const takesOutput = (input: WithdrawalLedgerClassificationInput): boolean =>
  Effect.runSync(
    judgeWithdrawal(input).pipe(
      Effect.map(({ validity }) => validity === "WithdrawalIsValid"),
      Effect.catchTag("WithdrawalValidationError", () => Effect.succeed(false)),
    ),
  );
