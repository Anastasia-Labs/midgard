/** What the page and its own server say to each other. */

/** Embedded in the page, so the first render needs no request for it. */
export type AppConfig = {
  readonly network: string;
  /** The origin this site is served from; the account message names it. */
  readonly origin: string;
  /** The public Midgard read node the browser talks to. */
  readonly nodeUrl: string;
  /** The deployment's identity. */
  readonly hubOraclePolicyId: string;
  /** Null when this site pays no test ada itself. */
  readonly faucet: { readonly dripLovelace: string } | null;
};

export const CONFIG_ELEMENT_ID = "midgard-config";

export type ApiError = {
  readonly error: string;
  /** Set when the same request can work after this long. */
  readonly retryAfterMs?: number;
};

/**
 * The least that can move either way. A request to be paid out locks almost
 * 4 ada of its own on Cardano, and may not lock more than it pays out.
 */
export const MIN_MOVE_LOVELACE = 5_000_000n;

/** The largest request the server reads. */
export const MAX_BODY_BYTES = 512 * 1024;

/** More coins than this would not fit in one Cardano transaction anyway. */
export const MAX_WALLET_COINS = 100;

/** The Cardano wallet a transaction is built for. */
export type WalletCoins = {
  readonly changeAddress: string;
  /** CIP-30 unspent outputs, CBOR hex. */
  readonly utxos: readonly string[];
};

export type DepositRequest = WalletCoins & {
  readonly l2Address: string;
  readonly lovelace: string;
};

export type WithdrawalRequest = WalletCoins & {
  /** The withdrawal body, CBOR hex, and its L2 owner's signature. */
  readonly bodyCbor: string;
  readonly signature: readonly [publicKey: string, signature: string];
};

export type BuiltTransaction = {
  readonly txHash: string;
  readonly txCbor: string;
  /** The deposit's or withdrawal's id, as the node's status endpoints take it. */
  readonly eventId: string;
  /** When a block may take the event, in Unix milliseconds. */
  readonly inclusionTime: number;
  /** When Cardano stops accepting the transaction, in Unix milliseconds. */
  readonly expiresAt: number;
  /** Ada set aside with the event, and returned after it is processed. */
  readonly heldLovelace: string;
};

export type SubmitRequest = {
  readonly txHash: string;
  readonly witnessSet: string;
};

export type FaucetRequest = { readonly address: string };

export type FaucetGrant = {
  readonly txHash: string;
  readonly lovelace: string;
};

export type AppStatus = {
  readonly cardano:
    | { readonly ok: true; readonly slotTime: number }
    | { readonly ok: false };
};
