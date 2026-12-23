/** What the page and its own server say to each other. */

/** Embedded in the page, so the first render needs no request for it. */
export type AppConfig = {
  readonly network: string;
  /** The public Midgard read node the browser talks to. */
  readonly nodeUrl: string;
  readonly walletUrl: string;
  readonly explorerUrl: string;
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

export type FaucetGrant = {
  readonly txHash: string;
  readonly lovelace: string;
};

export type AppStatus = {
  readonly cardano:
    | { readonly ok: true; readonly slotTime: number }
    | { readonly ok: false };
};
