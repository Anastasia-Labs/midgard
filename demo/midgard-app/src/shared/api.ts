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
};

export const CONFIG_ELEMENT_ID = "midgard-config";

export type ApiError = { readonly error: string };

export type AppStatus = {
  readonly cardano:
    | { readonly ok: true; readonly slotTime: number }
    | { readonly ok: false };
};
