import {
  classifyNativeMpfError,
  NATIVE_MPF_OWNER_DEFAULT_CAPS,
  type NativeKvClient,
  NativeMpfMutationRefused,
  NativeMpfRootNotRetained,
  NativeMpfRpcKind,
} from "@al-ft/midgard-mpf-native";

import { encodeStepOps } from "./engine.js";
import { LedgerEntryNotCanonical, LedgerNodeMissing } from "./errors.js";
import type { LedgerMutation } from "./ledger.js";
import { applyEventOpsChunksOnKv } from "./native-kv.helpers.js";
import type { exclusive } from "./store.js";

/**
 * A replica can lend its existing owner for stateless root calculations.
 * Keep the client private. An evidence reader cannot substitute a callback.
 */
export class LedgerScratch {
  readonly #client: () => Promise<NativeKvClient>;
  /** Cached event inputs must stop serving reads on retention or close. */
  revision = 0;
  constructor(
    client: () => Promise<NativeKvClient>,
    private readonly lock: ReturnType<typeof exclusive>,
    readonly managesOutputs: boolean,
  ) {
    this.#client = client;
  }
  /** Check the whole sequence in the owner's one retained replay slot.
   * A scratch check never stages, promotes or displaces a writer's branch.
   * A mutation or encoding refusal needs the ordinary step-by-step verdict. */
  static async eventRoots(
    scratch: LedgerScratch,
    root: string,
    batches: AsyncIterable<readonly (readonly LedgerMutation[])[]>,
  ) {
    return scratch.lock(async () => {
      const kv = await scratch.#client();
      const roots: string[] = [];
      try {
        const handle = await kv.fork(root, NativeMpfRpcKind.ForkRetained);
        try {
          for await (const batch of batches) {
            const { eventOps, canonical } = await encodeStepOps(batch);
            if (!canonical) return undefined;
            const applied = await applyEventOpsChunksOnKv({
              kv,
              handle,
              startRoot: roots.at(-1) ?? root,
              eventOps,
              transactional: roots.length !== 0,
            });
            for (const post of applied.eventRoots) roots.push(post);
          }
          return roots;
        } finally {
          await kv.discard(handle);
        }
      } catch (cause) {
        const error = classifyNativeMpfError(cause, root);
        if (error instanceof NativeMpfRootNotRetained)
          throw new LedgerNodeMissing(root);
        if (
          error instanceof NativeMpfMutationRefused ||
          error instanceof LedgerEntryNotCanonical
        )
          return undefined;
        throw error;
      }
    });
  }
  static async root(
    scratch: LedgerScratch,
    entries: readonly { key: Buffer; value: Buffer }[],
  ) {
    // Oversized RPC requests still use the ordinary local trie.
    if (entries.length > NATIVE_MPF_OWNER_DEFAULT_CAPS.maxOps) return undefined;
    const client = await scratch.#client();
    let bytes = 4;
    for (const { key, value } of entries)
      bytes += 8 + key.length + value.length;
    if (bytes > client.rpc.maxPayloadBytes) return undefined;
    return client.buildScratchRoot(entries);
  }
}
