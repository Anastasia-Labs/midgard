/**
 * The Cardano side of moving funds: builds unsigned deposits and withdrawals
 * for a wallet that lives in the user's browser, and passes on what that
 * wallet signs. It holds no key and submits only transactions it built.
 */
import {
  addressDataFromBech32,
  CardanoDatum,
  verifyWithdrawalSignatureCbor,
  WithdrawalBody,
} from "@al-ft/midgard-sdk/core";
import {
  buildUnsignedDepositTxWithMetadataProgram,
  buildUnsignedWithdrawalTxWithMetadataProgram,
  EventHistoryPredecessorConflictError,
  EventHistoryPredecessorProtectedError,
  resolveUserEventValidTo,
  type UserL1View,
} from "@al-ft/midgard-sdk/users";
import {
  readReferenceScript,
  type UserDeployment,
} from "@al-ft/midgard-user-cli";
import {
  CML,
  coreToUtxo,
  Data,
  getAddressDetails,
  OgmiosJsonRpcError,
  type UTxO,
} from "@lucid-evolution/lucid";
import { Effect, Either } from "effect";

import {
  type BuiltTransaction,
  type DepositRequest,
  type SubmitRequest,
  type WalletCoins,
  type WithdrawalRequest,
} from "../shared/api.js";
import { Refusal } from "./refusal.js";

/** Built transactions held for their signature; each expires in minutes. */
const MAX_PENDING = 2_000;
const MAX_CONFLICT_RETRIES = 3;
/** Cardano nodes' clocks trail this one, so a transaction is valid from the past. */
const LOWER_BOUND_BACKOFF_MS = 60_000;
/** Time for a person to read the wallet's prompt and type a password. */
const SIGNING_WINDOW_MS = 240_000;

/** A built transaction waiting for its wallet's signature. */
type Pending = {
  readonly cbor: string;
  readonly changeAddress: string;
  readonly expiresAt: number;
};

export type Bridge = {
  readonly buildDeposit: (request: DepositRequest) => Promise<BuiltTransaction>;
  readonly buildWithdrawal: (
    request: WithdrawalRequest,
  ) => Promise<BuiltTransaction>;
  readonly submit: (request: SubmitRequest) => Promise<string>;
};

const invalid = (message: string): never => {
  throw new Refusal(400, message);
};

const testnetAddress = (address: string, what: string): string => {
  try {
    if (getAddressDetails(address).networkId === 0) return address;
  } catch {
    // Not an address at all: the same answer.
  }
  return invalid(`${what} is not a test network address.`);
};

const readCoins = (coins: WalletCoins): readonly UTxO[] => {
  if (coins.utxos.length === 0)
    return invalid(
      "This Cardano wallet is empty. Add some test ADA to it first.",
    );
  try {
    return coins.utxos.map((cbor) => {
      const core = CML.TransactionUnspentOutput.from_cbor_hex(cbor);
      try {
        return coreToUtxo(core);
      } finally {
        core.free();
      }
    });
  } catch {
    return invalid("The wallet's coins could not be read.");
  }
};

/** An unsigned or wrongly signed withdrawal would lock its deposit in vain. */
const isSignedByOwner = ({ bodyCbor, signature }: WithdrawalRequest) => {
  try {
    const { l2_owner } = Data.from(bodyCbor, WithdrawalBody);
    return verifyWithdrawalSignatureCbor(bodyCbor, [...signature], l2_owner)
      .valid;
  } catch {
    return false;
  }
};

const LOCAL_FAILURES: readonly (readonly [RegExp, string])[] = [
  [
    /EXCESSIVE_COLLATERAL|collateral/iu,
    "This wallet needs one coin with at least 5 ADA and no tokens to cover Cardano's deposit for the transaction.",
  ],
  [
    /insufficient|not enough|exhausted|UTxO Balance/iu,
    "This wallet does not hold enough ADA for that amount plus the Cardano fee.",
  ],
  [
    /plain funding-wallet/iu,
    "This wallet has no plain ADA to spend. Send it some test ADA first.",
  ],
];

/** The innermost error a builder wrapped, and every message on the way. */
const causesOf = (failure: unknown): readonly unknown[] => {
  const causes: unknown[] = [];
  for (
    let cause: unknown = failure;
    cause !== undefined && cause !== null && causes.length < 10;
    cause = (cause as { readonly cause?: unknown }).cause
  )
    causes.push(cause);
  return causes;
};

const buildRefusal = (causes: readonly unknown[]): Refusal => {
  const text = causes.map(String).join(" ");
  const known = LOCAL_FAILURES.find(([pattern]) => pattern.test(text));
  if (known !== undefined) return new Refusal(422, known[1]);
  console.error("could not build a transaction:", ...causes);
  return new Refusal(
    502,
    "The transaction could not be prepared. Please try again in a minute.",
  );
};

export const createBridge = ({
  deployment,
  openView,
  now = Date.now,
}: {
  readonly deployment: UserDeployment;
  /** A fresh view of Cardano: each build selects its own user's wallet. */
  readonly openView: () => Promise<UserL1View>;
  readonly now?: () => number;
}): Bridge => {
  const pending = new Map<string, Pending>();

  const remember = (txHash: string, built: Pending): void => {
    for (const [hash, entry] of pending)
      if (entry.expiresAt < now() || pending.size >= MAX_PENDING)
        pending.delete(hash);
    pending.set(txHash, built);
  };

  type Builder<Metadata> = (
    view: UserL1View,
    walletInputs: readonly UTxO[],
    validity: { readonly validFrom: number; readonly validTo: number },
  ) => Effect.Effect<
    {
      readonly tx: {
        readonly toHash: () => string;
        readonly toCBOR: () => string;
      };
      readonly metadata: Metadata;
    },
    unknown
  >;

  const build = async <
    Metadata extends {
      readonly inclusionTime: number;
      readonly validTo: number;
    },
  >(
    coins: WalletCoins,
    builder: Builder<Metadata>,
    describe: (metadata: Metadata) => {
      readonly eventId: string;
      readonly heldLovelace: bigint;
    },
  ): Promise<BuiltTransaction> => {
    const changeAddress = testnetAddress(
      coins.changeAddress,
      "The wallet's address",
    );
    const walletInputs = readCoins(coins);
    const view = await openView();
    view.lucid.selectWallet.fromAddress(changeAddress, [...walletInputs]);
    for (let attempt = 0; ; attempt += 1) {
      const validFrom = now() - LOWER_BOUND_BACKOFF_MS;
      const result = await Effect.runPromise(
        Effect.either(
          builder(view, walletInputs, {
            validFrom,
            validTo: resolveUserEventValidTo(
              view.lucid,
              SIGNING_WINDOW_MS,
              now,
            ),
          }),
        ),
      );
      if (Either.isRight(result)) {
        const { tx, metadata } = result.right;
        const { eventId, heldLovelace } = describe(metadata);
        const txHash = tx.toHash();
        const txCbor = tx.toCBOR();
        remember(txHash, {
          cbor: txCbor,
          changeAddress,
          expiresAt: metadata.validTo,
        });
        return {
          txHash,
          txCbor,
          eventId,
          inclusionTime: metadata.inclusionTime,
          expiresAt: metadata.validTo,
          heldLovelace: heldLovelace.toString(),
        };
      }
      const causes = causesOf(result.left);
      const guarded = causes.find(
        (cause) => cause instanceof EventHistoryPredecessorProtectedError,
      );
      if (guarded !== undefined)
        throw new Refusal(
          503,
          "Another transfer is being recorded right now.",
          Math.max(
            1_000,
            Number(guarded.protectedUntil) + LOWER_BOUND_BACKOFF_MS - now(),
          ),
        );
      const raced = causes.some(
        (cause) => cause instanceof EventHistoryPredecessorConflictError,
      );
      if (!raced || attempt === MAX_CONFLICT_RETRIES)
        throw buildRefusal(causes);
    }
  };

  return {
    buildDeposit: (request) => {
      const l2Address = testnetAddress(
        request.l2Address,
        "The Midgard address",
      );
      const lovelace = BigInt(request.lovelace);
      return build(
        request,
        (view, walletInputs, validity) =>
          Effect.gen(function* () {
            const depositMinting = yield* Effect.tryPromise(() =>
              readReferenceScript(
                view,
                deployment.referenceScripts.depositMinting,
                "deposit minting",
              ),
            );
            return yield* buildUnsignedDepositTxWithMetadataProgram(
              view.lucid,
              deployment.contracts,
              {
                l2Address,
                l2Datum: null,
                lovelace,
                additionalAssets: {},
                walletInputs,
                validity,
                referenceScripts: { depositMinting },
              },
            );
          }),
        ({ depositEventId, structuralLovelace }) => ({
          eventId: depositEventId,
          heldLovelace: structuralLovelace,
        }),
      );
    },

    buildWithdrawal: (request) => {
      const { bodyCbor, signature } = request;
      if (!isSignedByOwner(request))
        return invalid("The withdrawal is not signed by its owner.");
      return build(
        request,
        (view, walletInputs, validity) =>
          Effect.gen(function* () {
            const refundAddress = yield* addressDataFromBech32(
              request.changeAddress,
            );
            const withdrawalMinting = yield* Effect.tryPromise(() =>
              readReferenceScript(
                view,
                deployment.referenceScripts.withdrawalMinting,
                "withdrawal minting",
              ),
            );
            return yield* buildUnsignedWithdrawalTxWithMetadataProgram(
              view.lucid,
              deployment.contracts,
              {
                bodyCbor,
                signature: [...signature],
                refundAddress,
                refundDatumCbor: Data.to("NoDatum", CardanoDatum),
                walletInputs,
                validity,
                referenceScripts: { withdrawalMinting },
              },
            );
          }),
        ({ withdrawalEventIdCbor, lockedLovelace }) => ({
          eventId: withdrawalEventIdCbor,
          heldLovelace: lockedLovelace,
        }),
      );
    },

    submit: async ({ txHash, witnessSet }) => {
      const built = pending.get(txHash);
      if (built === undefined || built.expiresAt < now())
        throw new Refusal(
          410,
          "This transaction waited too long for its signature. Nothing was sent; please start again.",
        );
      const { lucid } = await openView();
      // Lucid assembles a signed transaction only with a wallet selected.
      lucid.selectWallet.fromAddress(built.changeAddress, []);
      let signed;
      try {
        signed = await lucid
          .fromTx(built.cbor)
          .assemble([witnessSet])
          .complete();
      } catch (cause) {
        console.error(`could not read the signature for ${txHash}:`, cause);
        return invalid("The wallet's signature could not be read.");
      }
      try {
        await signed.submit();
      } catch (cause) {
        console.error(`could not submit ${txHash}:`, cause);
        throw cause instanceof OgmiosJsonRpcError
          ? new Refusal(
              409,
              "Cardano did not accept the transaction, so nothing left your wallet. Your wallet's coins may have just changed; please start again.",
            )
          : new Refusal(
              502,
              "Cardano could not be reached. Please try sending again.",
            );
      }
      return txHash;
    },
  };
};
