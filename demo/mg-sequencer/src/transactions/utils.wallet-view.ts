/**
 * Building and signing over the wallet view
 * (`services/intent-journal.wallet-view.ts`).
 *
 * - A builder reads the view of its wallet (`readSelectedWalletView`) and
 *   hands its UTxOs to coin selection explicitly (`presetWalletInputs`,
 *   never empty: `requireWalletViewInputs`). No builder pins a UTxO set on
 *   the wallet, and none reads the wallet from the provider.
 * - The node selects its wallets with `selectNodeWallet`, which keeps the
 *   seed's keys for the submit seam. The seam signs over the view
 *   (`signOverWalletView`): the own keys a transaction needs are found from
 *   the view's outputs, so a transaction spending the predicted change of a
 *   live own intent gets its witness. A wallet's own `signTx` would look its
 *   inputs up at the provider, which has not seen that change; it signs
 *   only where no follower runs, where the view is the provider's. A
 *   builder that already holds the outputs it spends signs over them
 *   (`signOverSpentOutputs`) without reading the view again: without a
 *   follower that read is the provider's address query, which a local node
 *   answers by scanning its whole UTxO set.
 * - The operator seed's payment key also owns its Enterprise address (the
 *   defense pocket). The operator wallet is selected with its pocket, so
 *   the seam reads that address's view too: a transaction spending only
 *   pocket outputs gets its witness. Other seeds sign over their Base view
 *   alone.
 */
import {
  CML,
  discoverOwnUsedTxKeyHashes,
  getAddressDetails,
  type LucidEvolution,
  type PrivateKey,
  type TxSignBuilder,
  type UTxO,
  type Wallet,
  walletFromSeed,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { IntentJournal } from "../services/intent-journal.js";
import {
  type NodeWalletView,
  WalletViewUnavailable,
} from "../services/intent-journal.wallet-view.js";
import { TxSignError } from "./utils.await-required-output-visibility.js";

type WalletSigner = Readonly<{
  /**
   * The seed's Base address, and for the operator seed the Enterprise
   * address of its payment key (the defense pocket).
   */
  addresses: readonly string[];
  /** Payment and stake private keys, by key hash. */
  keys: ReadonlyMap<string, PrivateKey>;
}>;

const signers = new WeakMap<Wallet, WalletSigner>();

const keyHashOf = (key: PrivateKey): string => {
  const priv = CML.PrivateKey.from_bech32(key);
  const pub = priv.to_public();
  const hash = pub.hash();
  try {
    return hash.to_hex();
  } finally {
    hash.free();
    pub.free();
    priv.free();
  }
};

/**
 * Selects the seed's wallet (Base address, account 0, as
 * `selectWallet.fromSeed`) on `lucid` and keeps its keys for
 * `signOverWalletView`. With `defensePocket` (the operator seed only) the
 * seam also signs over the view of the key's Enterprise address. With
 * `extraPaymentSignerSeed` the seam registers that seed's payment key for
 * witness-only co-signing (e.g. operator priority-window merges signed over
 * `required_signers`) without adding its address to the wallet view.
 */
export const selectNodeWallet = (
  lucid: LucidEvolution,
  seed: string,
  options: Readonly<{
    defensePocket?: boolean;
    extraPaymentSignerSeed?: string;
  }> = {},
): void => {
  lucid.selectWallet.fromSeed(seed);
  const wallet = lucid.wallet();
  const { address, paymentKey, stakeKey } = walletFromSeed(seed, {
    network: lucid.config().network,
    addressType: "Base",
    accountIndex: 0,
  });
  const keys = new Map<string, PrivateKey>([
    [keyHashOf(paymentKey).toLowerCase(), paymentKey],
  ]);
  if (stakeKey !== null) keys.set(keyHashOf(stakeKey).toLowerCase(), stakeKey);
  if (
    options.extraPaymentSignerSeed !== undefined &&
    options.extraPaymentSignerSeed.trim().length > 0
  ) {
    const { paymentKey: extraPaymentKey } = walletFromSeed(
      options.extraPaymentSignerSeed,
      {
        network: lucid.config().network,
        addressType: "Base",
        accountIndex: 0,
      },
    );
    keys.set(keyHashOf(extraPaymentKey).toLowerCase(), extraPaymentKey);
  }
  const addresses = [address];
  if (options.defensePocket === true)
    addresses.push(
      walletFromSeed(seed, {
        network: lucid.config().network,
        addressType: "Enterprise",
        accountIndex: 0,
      }).address,
    );
  signers.set(wallet, { addresses, keys });
};

/**
 * Whether `lucid`'s selected wallet can produce a payment witness for
 * `keyHash` — either via keys registered with `selectNodeWallet` (including
 * witness-only co-signers) or via the active wallet's own payment key hash.
 */
export const canSignForPaymentKeyHash = (
  lucid: LucidEvolution,
  keyHash: string,
): Effect.Effect<boolean> => {
  const normalized = keyHash.toLowerCase();
  const wallet = lucid.wallet();
  const signer = wallet === undefined ? undefined : signers.get(wallet);
  if (signer !== undefined) {
    return Effect.succeed(signer.keys.has(normalized));
  }
  return Effect.tryPromise(() => lucid.wallet().address()).pipe(
    Effect.map((walletAddress) => {
      const paymentCred = getAddressDetails(walletAddress).paymentCredential;
      return (
        paymentCred?.type === "Key" &&
        paymentCred.hash.toLowerCase() === normalized
      );
    }),
    Effect.catchAll(() => Effect.succeed(false)),
  );
};

/** The wallet view of `address` under the journal in scope. */
export const readWalletView = (
  lucid: LucidEvolution,
  address: string,
): Effect.Effect<NodeWalletView, WalletViewUnavailable, IntentJournal> =>
  Effect.flatMap(IntentJournal, (journal) =>
    journal.walletView(lucid, address),
  );

/** The wallet view of the wallet selected on `lucid`. */
export const readSelectedWalletView = (
  lucid: LucidEvolution,
): Effect.Effect<NodeWalletView, WalletViewUnavailable, IntentJournal> =>
  Effect.tryPromise({
    try: () => lucid.wallet().address(),
    catch: (cause) =>
      new WalletViewUnavailable({
        address: "<no wallet>",
        message: "no wallet is selected: there is no wallet view to read",
        cause,
      }),
  }).pipe(Effect.flatMap((address) => readWalletView(lucid, address)));

/**
 * The view's UTxOs for `presetWalletInputs`. Never empty: an empty preset
 * makes coin selection read the wallet from the provider.
 */
export const requireWalletViewInputs = (
  view: NodeWalletView,
  label: string,
): Effect.Effect<UTxO[], WalletViewUnavailable> =>
  view.utxos.length > 0
    ? Effect.succeed([...view.utxos])
    : Effect.fail(
        new WalletViewUnavailable({
          address: view.address,
          message: `the wallet view of ${view.address} has no spendable output to fund ${label}`,
          cause: "wallet_view_empty",
        }),
      );

/** The selected wallet's view, as `presetWalletInputs` for `label`. */
export const readSelectedWalletViewInputs = (
  lucid: LucidEvolution,
  label: string,
): Effect.Effect<UTxO[], WalletViewUnavailable, IntentJournal> =>
  readSelectedWalletView(lucid).pipe(
    Effect.flatMap((view) => requireWalletViewInputs(view, label)),
  );

/**
 * The selected wallet's address and view UTxOs, to fund `label` from inputs
 * the caller selects among them. An empty view is refused as for
 * `readSelectedWalletViewInputs`.
 */
export const readSelectedWalletFunding = (
  lucid: LucidEvolution,
  label: string,
): Effect.Effect<
  { readonly address: string; readonly utxos: UTxO[] },
  WalletViewUnavailable,
  IntentJournal
> =>
  readSelectedWalletView(lucid).pipe(
    Effect.flatMap((view) =>
      requireWalletViewInputs(view, label).pipe(
        Effect.map((utxos) => ({ address: view.address, utxos })),
      ),
    ),
  );

/**
 * Adds the selected node wallet's witnesses to `signBuilder` for the own
 * keys the transaction needs, found from the wallet views of the seed's
 * Base address and, for the operator wallet, its defense pocket, read now
 * (inputs and collaterals among their outputs; certificates, withdrawals
 * and required signers naming the keys). A wallet not selected with
 * `selectNodeWallet`
 * signs itself where no follower runs (its view is the provider's) and is
 * refused under a follower.
 */
export const signOverWalletView = (
  lucid: LucidEvolution,
  signBuilder: TxSignBuilder,
): Effect.Effect<TxSignBuilder, TxSignError, IntentJournal> =>
  Effect.gen(function* () {
    const txHash = signBuilder.toHash();
    const unavailable = (cause: WalletViewUnavailable) =>
      new TxSignError({
        message: `Failed to sign transaction: ${cause.message}`,
        cause,
        txHash,
      });
    const wallet = lucid.wallet();
    const signer = wallet === undefined ? undefined : signers.get(wallet);
    if (signer === undefined) {
      // A wallet selected some other way (a CLI user wallet, a test's own
      // wallet) keeps no keys here. Where no follower runs, its view is the
      // provider's UTxOs, which is exactly what the wallet's own `signTx`
      // reads (no node code pins a UTxO set): signing with it is signing
      // over the view. Under a follower it is refused.
      const view = yield* readSelectedWalletView(lucid).pipe(
        Effect.mapError(unavailable),
      );
      if (view.source === "provider") return signBuilder.sign.withWallet();
      return yield* Effect.fail(
        new TxSignError({
          message: `the wallet ${view.address} was not selected with selectNodeWallet: under a follower the node signs only over its wallet view`,
          cause: "wallet_without_view_signer",
          txHash,
        }),
      );
    }
    const views = yield* Effect.forEach(signer.addresses, (address) =>
      readWalletView(lucid, address).pipe(Effect.mapError(unavailable)),
    );
    return signWithOwnKeys(
      signer,
      signBuilder,
      views.flatMap((view) => view.utxos),
    );
  });

/**
 * Adds the selected node wallet's witnesses for the own keys the
 * transaction needs, found from `spent`: the outputs its inputs and
 * collaterals spend, which the caller selected from the wallet view or
 * predicted as the change of its own live transaction. No view is read. A
 * wallet not selected with `selectNodeWallet` signs as in
 * `signOverWalletView`.
 */
export const signOverSpentOutputs = (
  lucid: LucidEvolution,
  signBuilder: TxSignBuilder,
  spent: readonly UTxO[],
): Effect.Effect<TxSignBuilder, TxSignError, IntentJournal> =>
  Effect.suspend(() => {
    const wallet = lucid.wallet();
    const signer = wallet === undefined ? undefined : signers.get(wallet);
    return signer === undefined
      ? signOverWalletView(lucid, signBuilder)
      : Effect.succeed(signWithOwnKeys(signer, signBuilder, spent));
  });

const signWithOwnKeys = (
  signer: WalletSigner,
  signBuilder: TxSignBuilder,
  ownOutputs: readonly UTxO[],
): TxSignBuilder => {
  const needed = new Set(
    discoverOwnUsedTxKeyHashes(
      signBuilder.toTransaction(),
      [...signer.keys.keys()],
      [...ownOutputs],
    ),
  );
  for (const keyHash of needed)
    signBuilder.sign.withPrivateKey(signer.keys.get(keyHash) as PrivateKey);
  return signBuilder;
};
