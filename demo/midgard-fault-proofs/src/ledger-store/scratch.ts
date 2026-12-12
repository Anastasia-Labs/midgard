import {
  NATIVE_MPF_OWNER_DEFAULT_CAPS,
  type NativeKvClient,
} from "@al-ft/midgard-mpf-native";

/**
 * A replica can lend its existing owner for stateless root calculations.
 * Keep the client private. An evidence reader cannot substitute a callback.
 */
export class LedgerScratch {
  readonly #client: () => Promise<NativeKvClient>;
  constructor(client: () => Promise<NativeKvClient>) {
    this.#client = client;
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
