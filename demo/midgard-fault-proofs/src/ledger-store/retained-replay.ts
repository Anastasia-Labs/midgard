import {
  classifyNativeMpfError,
  decodeRootAdopted,
  NATIVE_MPF_OWNER_DEFAULT_CAPS as caps,
  type NativeChildRpc,
  type NativeMpfGenerationHandle,
  type NativeMpfOwnerClient,
  NativeMpfRpcKind,
  parsePromotionRecordsMap,
} from "@al-ft/midgard-mpf-native";

import { encodeStepOps } from "./engine.js";
import {
  type Ledger,
  type LedgerMutation,
  type LedgerSource,
  LedgerValue,
} from "./ledger.js";
import { applyEventOpsChunksOnKv } from "./native-kv.helpers.js";
import { type Overlay, overlayOver } from "./overlay.js";
import { exclusive } from "./store.js";

/**
 * One branch in the owner's memory, independent of the canonical worker forks.
 * Immutable ledger values keep their logs so sibling applies, reads of earlier
 * steps and a restarted child can rebuild a displaced branch.
 */
export const createRetainedReplay = (
  source: LedgerSource,
  owner: Required<
    Pick<
      NativeMpfOwnerClient,
      "fork" | "applyEvents" | "applyIncremental" | "discard"
    >
  >,
  getRpc: () => Promise<NativeChildRpc>,
) => {
  const lock = exclusive();
  type Step = {
    readonly parent: Branch;
    readonly logs: readonly Buffer[];
    readonly inserts: number | undefined;
  };
  // The owner must not keep a rejected block's output bytes or logs alive.
  let active: WeakMap<Branch, NativeMpfGenerationHandle> | undefined;

  // Serialize use of the single detached slot. On failure no stale handle
  // survives, even when the native child dies between two requests.
  const runLocked = async <A>(
    ledger: Branch,
    work: (
      handle: NativeMpfGenerationHandle,
      rpc: NativeChildRpc,
    ) => Promise<{ value: A; next?: Branch }>,
  ): Promise<A> => {
    const rpc = await getRpc();
    const previous = active?.get(ledger);
    active = undefined;
    let handle: NativeMpfGenerationHandle | undefined;
    try {
      if (previous !== undefined && rpc.epoch.equals(previous.ownerEpoch)) {
        handle = previous;
      } else {
        const missing: Branch[] = [];
        let base = ledger;
        while (base.step !== undefined) {
          missing.push(base);
          base = base.step.parent;
        }
        handle = await owner.fork(base.root);
        let root = base.root;
        let fresh = true;
        for (const branch of missing.reverse()) {
          for (const log of branch.step!.logs) {
            const applied = fresh
              ? await owner.applyEvents(handle, log)
              : await owner.applyIncremental(handle, log);
            fresh = false;
            root = applied.candidateRoot;
          }
          if (root !== branch.root) {
            throw new Error("Restored side replay reached a different root");
          }
        }
      }
      const result = await work(handle, rpc);
      if (result.next !== undefined)
        active = new WeakMap([[result.next, handle]]);
      return result.value;
    } catch (error) {
      if (handle !== undefined)
        await owner.discard(handle).catch(() => undefined);
      throw error;
    }
  };

  class Branch extends LedgerValue {
    constructor(
      root: string,
      public step?: Step,
      private readonly produced?: Overlay,
    ) {
      super(root, undefined, undefined, source);
    }

    protected override get outputOverlay() {
      return this.produced;
    }

    override async beforeAccess(): Promise<void> {
      if (this.step === undefined || this.overlay !== undefined) return;
      await lock(async () => {
        if (this.step === undefined || this.overlay !== undefined) return;
        const nodes = await runLocked(this, async (handle, rpc) => {
          const { bytes } = await rpc.promotion(
            handle.generationId,
            caps.promotionTimeoutMs,
          );
          return { value: parsePromotionRecordsMap(bytes), next: this };
        });
        this.overlay = {
          nodes,
          outputs: new Map(),
          parent: undefined,
          size: nodes.size,
        };
      });
    }

    override async apply(
      mutations: readonly LedgerMutation[],
    ): Promise<Ledger> {
      return (await this.applySteps([mutations])).ledger;
    }

    override async applySteps(
      steps: readonly (readonly LedgerMutation[])[],
    ): Promise<{ readonly ledger: Ledger; readonly roots: readonly string[] }> {
      if (steps.every((step) => step.length === 0))
        return { ledger: this, roots: steps.map(() => this.root) };
      const { eventOps, outputs, canonical } = await encodeStepOps(steps);
      const logs: Buffer[] = [];
      try {
        return await lock(() =>
          runLocked(this, async (handle) => {
            const result = await applyEventOpsChunksOnKv({
              kv: owner,
              handle,
              startRoot: this.root,
              eventOps,
              transactional: this.step !== undefined,
              onMutated: (log) => logs.push(log),
            });
            const prior = this.step === undefined ? 0 : this.step.inserts;
            const next = new Branch(
              result.candidateRoot,
              {
                parent: this,
                logs,
                inserts:
                  canonical && prior !== undefined
                    ? prior + outputs.size
                    : undefined,
              },
              overlayOver(this.produced, new Map(), outputs),
            );
            return { value: { ledger: next, roots: result.eventRoots }, next };
          }),
        );
      } catch (cause) {
        return this.mapNativeApplyError(
          classifyNativeMpfError(cause),
          steps.flat(),
        );
      }
    }
  }

  return {
    at: (root: string): Ledger => new Branch(root),
    persist: (ledger: Ledger) =>
      lock(async () => {
        if (!(ledger instanceof Branch) || ledger.step === undefined)
          return undefined;
        const { inserts } = ledger.step;
        return runLocked(ledger, async (handle, rpc) => {
          const { payload } = await rpc.request(
            NativeMpfRpcKind.AdoptRetained,
            Buffer.concat([
              handle.generationId,
              Buffer.from(ledger.root, "hex"),
            ]),
            NativeMpfRpcKind.RootAdopted,
            false,
            caps.promotionTimeoutMs,
          );
          const { root, epoch } = decodeRootAdopted(payload);
          if (root !== ledger.root)
            throw new Error("Retained root adoption mismatch");
          // KV now serves membership and proofs. Keep output bytes until SQL
          // has caught up, releasing the replay logs and any materialized nodes.
          ledger.step = undefined;
          ledger.overlay = undefined;
          return { value: { handle, epoch, inserts } };
        });
      }),
  };
};
