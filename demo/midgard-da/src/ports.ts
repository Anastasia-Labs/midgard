import type { DaOutRef } from "./types.js";
export type CelestiaSubmitBlobRequest = {
  readonly namespaceBase64: string;
  readonly dataBase64: string;
  readonly shareVersion: number;
  readonly commitmentBase64: string;
  readonly gasPrice?: number;
};

export type CelestiaGetBlobRequest = {
  readonly height: bigint;
  readonly namespaceBase64: string;
  readonly commitmentBase64: string;
};

export type CelestiaGetBlobResponse = {
  readonly dataBase64: string;
};

/** Celestia JSON-RPC transport (HTTP fetch or mock/fake). */
export type CelestiaRpcPort = {
  submitBlob(
    request: CelestiaSubmitBlobRequest,
    signal?: AbortSignal,
  ): Promise<bigint>;
  getBlob(
    request: CelestiaGetBlobRequest,
    signal?: AbortSignal,
  ): Promise<CelestiaGetBlobResponse | null>;
  getNetworkHeadHeight(signal?: AbortSignal): Promise<bigint>;
};

export type CommitteeCommitL1Context = {
  readonly daParamsOutRef: DaOutRef;
  /** Concatenated 32-byte Ed25519 verification keys in canonical committee order. */
  readonly committeeVkeysHex: string;
  readonly daThreshold: number;
  readonly poolOutRef: DaOutRef;
  readonly poolStatus: "Bonded" | "Withdrawing";
  readonly poolLovelace: bigint;
  readonly poolFloorLovelace: bigint;
  readonly daBondLovelace: bigint;
};

/** Read-only L1 context for committee attestation. */
export type CommitteeL1ReadPort = {
  readCommitContext(signal?: AbortSignal): Promise<CommitteeCommitL1Context>;
};
