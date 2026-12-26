import { readFile } from "node:fs/promises";
import { totalmem } from "node:os";

import { NATIVE_MPF_OWNER_NODE_CACHE_BYTES } from "./protocol.js";

const MI_B = 1024 * 1024;
const GI_B = 1024 * MI_B;

/** Runtime headroom reserved beside the V8 heap and owner trie cache (1 GiB). */
export const NATIVE_OWNER_MIN_RUNTIME_HEADROOM_BYTES = GI_B;
const SEQUENCER_CACHE_MIN_BYTES = NATIVE_MPF_OWNER_NODE_CACHE_BYTES; // 1 GiB
const SEQUENCER_CACHE_MAX_BYTES = 8 * GI_B;
const REPLICA_CGROUP_CACHE_MIN_BYTES = 64 * MI_B;
const REPLICA_HOST_CACHE_MIN_BYTES = 512 * MI_B;
const REPLICA_CACHE_MAX_BYTES = 4 * GI_B;

const clamp = (value: number, min: number, max: number): number =>
  Math.min(max, Math.max(min, value));

export type NativeOwnerCgroupMemoryBudget =
  | { readonly kind: "finite"; readonly limitBytes: number }
  | { readonly kind: "unlimited" }
  | { readonly kind: "unavailable"; readonly containerized: boolean };

export const parseNativeOwnerCgroupMemoryLimit = (
  value: string,
):
  | Extract<
      NativeOwnerCgroupMemoryBudget,
      { readonly kind: "finite" | "unlimited" }
    >
  | undefined => {
  const normalized = value.trim();
  if (normalized === "max") return { kind: "unlimited" };
  if (!/^[0-9]+$/.test(normalized)) return undefined;
  const parsed = BigInt(normalized);
  if (parsed >= 1n << 60n) return { kind: "unlimited" };
  return parsed > 0n && parsed <= BigInt(Number.MAX_SAFE_INTEGER)
    ? { kind: "finite", limitBytes: Number(parsed) }
    : undefined;
};

export const readCgroupMemoryBudget =
  async (): Promise<NativeOwnerCgroupMemoryBudget> => {
    const candidates = ["/sys/fs/cgroup/memory.max"];
    try {
      const membership = await readFile("/proc/self/cgroup", "utf8");
      const unified = membership
        .split("\n")
        .find((line) => line.startsWith("0::"))
        ?.slice(3);
      if (unified !== undefined) {
        candidates.unshift(
          `/sys/fs/cgroup${unified === "/" ? "" : unified}/memory.max`,
        );
      }
    } catch {
      // The fixed root candidate still covers ordinary container cgroup mounts.
    }
    candidates.push("/sys/fs/cgroup/memory/memory.limit_in_bytes");
    for (const path of candidates) {
      try {
        const value = (await readFile(path, "utf8")).trim();
        const parsed = parseNativeOwnerCgroupMemoryLimit(value);
        if (parsed !== undefined) return parsed;
      } catch {
        // Try the next supported cgroup layout.
      }
    }
    const containerized = await Promise.any(
      ["/.dockerenv", "/run/.containerenv"].map((path) =>
        readFile(path).then(() => true),
      ),
    ).catch(() => false);
    return { kind: "unavailable", containerized };
  };

/**
 * Programmatically sizes the sequencer `architecture-g-owner` trie node cache
 * from the container's cgroup memory budget (above V8 heap + 1 GiB headroom)
 * or host RAM when unconstrained. Never drops below the 1 GiB sequencer floor
 * so undersized containers still fail fast in runtime budget enforcement.
 */
export const resolveNativeMpfSequencerNodeCacheBytes = ({
  cgroup,
  v8HeapLimitBytes,
  totalMemBytes = totalmem(),
}: {
  readonly cgroup: NativeOwnerCgroupMemoryBudget;
  readonly v8HeapLimitBytes: number;
  readonly totalMemBytes?: number;
}): number => {
  if (cgroup.kind === "finite") {
    const availableAboveFloor =
      cgroup.limitBytes -
      v8HeapLimitBytes -
      NATIVE_OWNER_MIN_RUNTIME_HEADROOM_BYTES;
    return clamp(
      Math.floor(availableAboveFloor / 2),
      SEQUENCER_CACHE_MIN_BYTES,
      SEQUENCER_CACHE_MAX_BYTES,
    );
  }
  return clamp(
    Math.floor(totalMemBytes / 8),
    SEQUENCER_CACHE_MIN_BYTES,
    SEQUENCER_CACHE_MAX_BYTES,
  );
};

/**
 * Programmatically sizes the replica (`mg-node` / `mg-challenger`) trie node
 * cache from container cgroup limits (25%, clamped to 64 MiB–4 GiB) or host
 * RAM (1/16, clamped to 512 MiB–4 GiB).
 */
export const resolveNativeMpfReplicaNodeCacheBytes = ({
  cgroup,
  totalMemBytes = totalmem(),
}: {
  readonly cgroup: NativeOwnerCgroupMemoryBudget;
  readonly totalMemBytes?: number;
}): number => {
  if (cgroup.kind === "finite") {
    return clamp(
      Math.floor(cgroup.limitBytes / 4),
      REPLICA_CGROUP_CACHE_MIN_BYTES,
      REPLICA_CACHE_MAX_BYTES,
    );
  }
  if (cgroup.kind === "unavailable" && cgroup.containerized) {
    return REPLICA_HOST_CACHE_MIN_BYTES;
  }
  return clamp(
    Math.floor(totalMemBytes / 16),
    REPLICA_HOST_CACHE_MIN_BYTES,
    REPLICA_CACHE_MAX_BYTES,
  );
};
