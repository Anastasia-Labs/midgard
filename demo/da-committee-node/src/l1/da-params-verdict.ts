import type {
  FactStore,
  FollowStatus,
  OutRef,
} from "@al-ft/midgard-l1-follower";

import type { CommitteeConfig } from "../config.committee-config.js";
import type {
  DaAttestationChainReader,
  OnChainDaParams,
} from "./da-attestation-reader.js";

/** Why the on-chain DA params do not back this member's config, if they do not. */
export const daParamsMismatch = (
  onChain: OnChainDaParams,
  configured: CommitteeConfig["daParams"],
): string | undefined =>
  onChain.committeeHex !== configured.committeeHex
    ? "on-chain DA committee does not match committee node config"
    : onChain.committeeSignersHash !== configured.committeeSignersHash
      ? "on-chain DA committee_signers_hash does not match committee node config"
      : onChain.threshold !== configured.threshold
        ? "on-chain DA threshold does not match committee node config"
        : undefined;

/**
 * Whether the L1 DA parameters back this member's committee config: they
 * match, they differ (the reason says how), or they have not been read (the
 * reason says why). The member signs only on `match`.
 */
export type DaParamsVerdict =
  | Readonly<{ kind: "match" }>
  | Readonly<{ kind: "mismatch"; reason: string }>
  | Readonly<{ kind: "unread"; reason: string }>;

const outRefOf = (label: string): OutRef => {
  const [txHash = "", index = ""] = label.split("#");
  return { txHash: Buffer.from(txHash, "hex"), index: Number(index) };
};

const failure = (error: unknown): string =>
  error instanceof Error ? error.message : String(error);

/**
 * Holds the DA-parameters verdict. It reads the parameters again only when
 * the follower has moved and the output it last read is no longer live: a
 * change on L1 spends that output, and a rollback of its creation removes
 * it, so a live output means the parameters it carries still stand. Until a
 * read succeeds it reads once per follower position.
 */
export class DaParamsCheck {
  readonly #reader: DaAttestationChainReader;
  readonly #store: Pick<FactStore, "isTrackedLive">;
  readonly #configured: CommitteeConfig["daParams"];
  readonly #onMatch: () => void;
  #verdict: DaParamsVerdict = { kind: "unread", reason: "not read yet" };
  #outRef: OutRef | null = null;
  #readAt: string | null = null;
  #queue: Promise<unknown> = Promise.resolve();

  /** `onMatch` runs each time the verdict becomes `match`. */
  constructor(
    reader: DaAttestationChainReader,
    store: Pick<FactStore, "isTrackedLive">,
    configured: CommitteeConfig["daParams"],
    onMatch: () => void,
  ) {
    this.#reader = reader;
    this.#store = store;
    this.#configured = configured;
    this.#onMatch = onMatch;
  }

  current(): DaParamsVerdict {
    return this.#verdict;
  }

  /** Takes a follower status; calls run one after another. */
  observe(status: Pick<FollowStatus, "cursor">): Promise<DaParamsVerdict> {
    const next = this.#queue.then(() => this.#check(status));
    this.#queue = next.catch(() => undefined);
    return next;
  }

  async #check(status: Pick<FollowStatus, "cursor">): Promise<DaParamsVerdict> {
    const cursor = status.cursor;
    if (cursor === null) return this.#verdict;
    const at = `${cursor.generation}:${cursor.slot}`;
    if (this.#readAt === at) return this.#verdict;
    if (this.#outRef !== null && this.#store.isTrackedLive(this.#outRef))
      return this.#verdict;
    this.#readAt = at;
    const before = this.#verdict.kind;
    try {
      const onChain = await this.#reader.fetchDaParams();
      this.#outRef = outRefOf(onChain.outRef);
      const reason = daParamsMismatch(onChain, this.#configured);
      this.#verdict =
        reason === undefined ? { kind: "match" } : { kind: "mismatch", reason };
    } catch (error) {
      this.#outRef = null;
      this.#verdict = { kind: "unread", reason: failure(error) };
    }
    if (this.#verdict.kind === "match" && before !== "match") this.#onMatch();
    return this.#verdict;
  }
}
