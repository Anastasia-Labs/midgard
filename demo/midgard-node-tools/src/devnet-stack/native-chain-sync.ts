import {
  type NativeStreamInput,
  type WatcherNativeChainSyncRuntime,
} from "./native-chain-sync.exact-record.js";
import { startNativeSupervisor } from "./native-chain-sync.start-native-supervisor.js";

export const startWatcherNativeChainSync = async (
  input: NativeStreamInput,
): Promise<WatcherNativeChainSyncRuntime> => {
  const { intersection, ...rest } = input;
  return await startNativeSupervisor({
    ...rest,
    intersections: [intersection],
    operation: Object.freeze({ kind: "stream" }),
  });
};
