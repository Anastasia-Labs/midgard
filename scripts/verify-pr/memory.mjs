import { readdirSync, readFileSync } from "node:fs";

/**
 * Samples descendant process-tree VmRSS (MiB) via Linux `/proc` and host
 * memory headroom via `/proc/meminfo`. On non-Linux hosts without `/proc`,
 * reports only the verifier's own RSS and `null` for child processes rather
 * than attributing the verifier's RSS to children.
 */
export const sampleProcMemory = ({
  rootPids = [process.pid],
  readDir = (dir) => readdirSync(dir),
  readFile = (path) => readFileSync(path, "utf8"),
} = {}) => {
  const childrenByParent = new Map();
  const rssKbByPid = new Map();
  try {
    for (const entry of readDir("/proc")) {
      if (!/^\d+$/u.test(entry)) continue;
      const pid = Number(entry);
      try {
        const stat = readFile(`/proc/${entry}/stat`);
        const ppid = Number(
          stat.slice(stat.lastIndexOf(")") + 2).split(" ")[1],
        );
        if (Number.isInteger(ppid)) {
          const list = childrenByParent.get(ppid) ?? [];
          list.push(pid);
          childrenByParent.set(ppid, list);
        }
        const match = /^VmRSS:\s+(\d+)\s+kB$/mu.exec(
          readFile(`/proc/${entry}/status`),
        );
        if (match !== null) rssKbByPid.set(pid, Number(match[1]));
      } catch {
        // Process exited mid-scan.
      }
    }
  } catch {
    const ownMiB = Number(
      (process.memoryUsage().rss / (1024 * 1024)).toFixed(1),
    );
    return {
      rssMiBByRoot: new Map(
        rootPids.map((pid) => [pid, pid === process.pid ? ownMiB : null]),
      ),
      hostUsedGiB: undefined,
      hostAvailGiB: undefined,
    };
  }
  const rssMiBByRoot = new Map();
  for (const rootPid of rootPids) {
    const seen = new Set();
    const queue = [rootPid];
    let totalKb = 0;
    while (queue.length > 0) {
      const current = queue.pop();
      if (seen.has(current)) continue;
      seen.add(current);
      totalKb += rssKbByPid.get(current) ?? 0;
      for (const child of childrenByParent.get(current) ?? [])
        queue.push(child);
    }
    rssMiBByRoot.set(rootPid, Number((totalKb / 1024).toFixed(1)));
  }
  let hostUsedGiB;
  let hostAvailGiB;
  try {
    const meminfo = readFile("/proc/meminfo");
    const total = /^MemTotal:\s+(\d+)\s+kB$/mu.exec(meminfo);
    const avail = /^MemAvailable:\s+(\d+)\s+kB$/mu.exec(meminfo);
    if (total && avail) {
      const totalKb = Number(total[1]);
      const availKb = Number(avail[1]);
      hostAvailGiB = Number((availKb / (1024 * 1024)).toFixed(2));
      hostUsedGiB = Number(((totalKb - availKb) / (1024 * 1024)).toFixed(2));
    }
  } catch {
    // Non-Linux host.
  }
  return { rssMiBByRoot, hostUsedGiB, hostAvailGiB };
};

export const createMemoryMonitor = (intervalMs = 500) => {
  const tracked = new Map();
  let overallPeakRssMiB = 0;
  let hostPeakUsedGiB;
  let hostMinAvailGiB;
  let stopped = false;
  const sample = () => {
    const pids = [
      process.pid,
      ...[...tracked.values()].map((entry) => entry.pid),
    ];
    const snap = sampleProcMemory({ rootPids: pids });
    const ownRss = snap.rssMiBByRoot.get(process.pid);
    if (typeof ownRss === "number" && ownRss > overallPeakRssMiB) {
      overallPeakRssMiB = ownRss;
    }
    for (const entry of tracked.values()) {
      const rss = snap.rssMiBByRoot.get(entry.pid);
      if (typeof rss === "number") {
        entry.peakRssMiB =
          entry.peakRssMiB === null ? rss : Math.max(entry.peakRssMiB, rss);
      }
    }
    if (snap.hostUsedGiB !== undefined) {
      hostPeakUsedGiB =
        hostPeakUsedGiB === undefined
          ? snap.hostUsedGiB
          : Math.max(hostPeakUsedGiB, snap.hostUsedGiB);
    }
    if (snap.hostAvailGiB !== undefined) {
      hostMinAvailGiB =
        hostMinAvailGiB === undefined
          ? snap.hostAvailGiB
          : Math.min(hostMinAvailGiB, snap.hostAvailGiB);
    }
  };
  const timer = setInterval(sample, intervalMs);
  timer.unref();
  return {
    track(key, pid) {
      tracked.set(key, { pid, peakRssMiB: null });
      sample();
    },
    finish(key) {
      sample();
      const peak = tracked.get(key)?.peakRssMiB ?? null;
      tracked.delete(key);
      return peak;
    },
    stop() {
      if (!stopped) {
        stopped = true;
        clearInterval(timer);
        sample();
      }
      return {
        overallPeakRssMiB: Number(overallPeakRssMiB.toFixed(1)),
        hostPeakUsedGiB,
        hostMinAvailGiB,
      };
    },
  };
};
