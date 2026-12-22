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
  type LucidEvolution,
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
import { sendToCardano } from "./send-to-cardano.js";

/** Built transactions held for their signature; each expires in minutes. */
const MAX_PENDING = 2_000;
const MAX_CONFLICT_RETRIES = 3;
/** Cardano makes a block about this often, and only a block moves its time on. */
const BLOCK_INTERVAL_MS = 20_000;
/** Time for a person to read the wallet's prompt and type a password. */
const SIGNING_WINDOW_MS = 240_000;

/** A built transaction waiting for its wallet's signature. */
type Pending = {
  readonly cbor: string;
  /** Has the wallet it was built for selected, which adding a signature needs. */
  readonly lucid: LucidEvolution;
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
    /collateral/iu,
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

export const createBridge = async ({
  deployment,
  openView,
  now = Date.now,
}: {
  readonly deployment: UserDeployment;
  /** A fresh view of Cardano: each build selects its own user's wallet. */
  readonly openView: () => Promise<UserL1View>;
  readonly now?: () => number;
}): Promise<Bridge> => {
  const pending = new Map<string, Pending>();
  const scripts = deployment.referenceScripts;
  const startupView = await openView();
  const [depositMinting, withdrawalMinting] = await Promise.all([
    readReferenceScript(startupView, scripts.depositMinting, "deposit minting"),
    readReferenceScript(
      startupView,
      scripts.withdrawalMinting,
      "withdrawal minting",
    ),
  ]);

  const remember = (txHash: string, built: Pending): void => {
    for (const [hash, entry] of pending)
      if (entry.expiresAt < now() || pending.size >= MAX_PENDING)
        pending.delete(hash);
    pending.set(txHash, built);
  };

  type Builder<Metadata> = (
    lucid: LucidEvolution,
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
    const walletInputs = readCoins(coins);
    const { lucid, indexedSlot } = await openView();
    lucid.selectWallet.fromAddress(coins.changeAddress, [...walletInputs]);
    for (let attempt = 0; ; attempt += 1) {
      // The ledger's time is its latest block's: a later start is refused as
      // too early, however long ago that block was.
      const validFrom = lucid.slotToUnixTime(await indexedSlot());
      const result = await Effect.runPromise(
        Effect.either(
          builder(lucid, walletInputs, {
            validFrom,
            validTo: resolveUserEventValidTo(lucid, SIGNING_WINDOW_MS, now),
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
          lucid,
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
          Math.max(0, Number(guarded.protectedUntil) - now()) +
            BLOCK_INTERVAL_MS,
        );
      const raced = causes.some(
        (cause) => cause instanceof EventHistoryPredecessorConflictError,
      );
      if (!raced || attempt === MAX_CONFLICT_RETRIES)
        throw buildRefusal(causes);
    }
  };

  return {
    buildDeposit: (request) =>
      build(
        request,
        (lucid, walletInputs, validity) =>
          buildUnsignedDepositTxWithMetadataProgram(
            lucid,
            deployment.contracts,
            {
              l2Address: request.l2Address,
              l2Datum: null,
              lovelace: BigInt(request.lovelace),
              additionalAssets: {},
              walletInputs,
              validity,
              referenceScripts: { depositMinting },
            },
          ),
        ({ depositEventId, structuralLovelace }) => ({
          eventId: depositEventId,
          heldLovelace: structuralLovelace,
        }),
      ),

    buildWithdrawal: (request) => {
      const { bodyCbor, signature } = request;
      if (!isSignedByOwner(request))
        return invalid("The withdrawal is not signed by its owner.");
      return build(
        request,
        (lucid, walletInputs, validity) =>
          addressDataFromBech32(request.changeAddress).pipe(
            Effect.flatMap((refundAddress) =>
              buildUnsignedWithdrawalTxWithMetadataProgram(
                lucid,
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
              ),
            ),
          ),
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
      let signed;
      try {
        signed = await built.lucid
          .fromTx(built.cbor)
          .assemble([witnessSet])
          .complete();
      } catch (cause) {
        console.error(`could not read the signature for ${txHash}:`, cause);
        return invalid("The wallet's signature could not be read.");
      }
      const sent = await sendToCardano(signed);
      if (sent === "refused")
        throw new Refusal(
          409,
          "Cardano did not accept the transaction, so nothing left your wallet. Your wallet's coins may have just changed; please start again.",
        );
      if (sent === "unknown")
        throw new Refusal(
          502,
          "The transaction was sent, but Cardano has not confirmed receiving it. It may still arrive in a few minutes.",
        );
      return txHash;
    },
  };
};
