import { spawnSync } from "node:child_process";
import { randomUUID } from "node:crypto";
import {
  existsSync,
  lstatSync,
  mkdirSync,
  readFileSync,
  readdirSync,
  realpathSync,
  rmSync,
  readlinkSync,
  openSync,
  closeSync,
  unlinkSync,
  rmdirSync,
} from "node:fs";
import { tmpdir } from "node:os";
import { resolve } from "node:path";
import { setTimeout as delay } from "node:timers/promises";

import { atomicJson, json, sha256 } from "./files.mjs";

const HAS_PROC = existsSync("/proc/self/stat");

let cachedPortableBootId;
const portableBootId = () => {
  if (cachedPortableBootId !== undefined) return cachedPortableBootId;
  const sysctl = spawnSync("sysctl", ["-n", "kern.boottime"], {
    encoding: "utf8",
    timeout: 5_000,
  });
  const seed =
    sysctl.status === 0 && sysctl.stdout.trim()
      ? sysctl.stdout.trim()
      : `${process.platform}:${Math.floor(Date.now() / 60_000)}`;
  const hex = sha256(seed).slice(0, 32);
  cachedPortableBootId = `${hex.slice(0, 8)}-${hex.slice(8, 12)}-${hex.slice(12, 16)}-${hex.slice(16, 20)}-${hex.slice(20, 32)}`;
  return cachedPortableBootId;
};

const portableProcessIdentity = (pid) => {
  const probe = spawnSync(
    "ps",
    ["-o", "ppid=,pgid=,state=,lstart=", "-p", String(pid)],
    {
      encoding: "utf8",
      timeout: 5_000,
    },
  );
  if (probe.error || probe.status !== 0) return undefined;
  const line = probe.stdout.trim();
  if (!line) return undefined;
  const match = /^(\d+)\s+(\d+)\s+(\S+)\s+(.+)$/u.exec(line);
  if (!match) return undefined;
  return {
    pid,
    start: match[4].trim().replace(/\s+/gu, " "),
    parent: Number(match[1]),
    boot: portableBootId(),
    namespace: "host",
    state: match[3][0] ?? "R",
    group: Number(match[2]),
  };
};

export const resourceDirectory = () => {
  const directory = resolve(
    tmpdir(),
    `midgard-contrib-${process.getuid?.() ?? "local"}`,
  );
  mkdirSync(directory, { mode: 0o700, recursive: true });
  const stats = lstatSync(directory);
  if (
    !stats.isDirectory() ||
    stats.isSymbolicLink() ||
    (stats.mode & 0o077) !== 0 ||
    (process.getuid && stats.uid !== process.getuid())
  ) {
    throw new Error(`unsafe resource registry permissions/owner: ${directory}`);
  }
  return directory;
};

export const processIdentity = (pid = process.pid) => {
  if (!HAS_PROC) return portableProcessIdentity(pid);
  try {
    // Linux stat comm may contain spaces or parentheses; fields start after
    // the LAST ')'. starttime is field 22, ppid field 4.
    const stat = readFileSync(`/proc/${pid}/stat`, "utf8");
    const fields = stat.slice(stat.lastIndexOf(")") + 2).split(" ");
    return {
      pid,
      start: fields[19],
      parent: Number(fields[1]),
      boot: readFileSync("/proc/sys/kernel/random/boot_id", "utf8").trim(),
      namespace: readlinkSync(`/proc/${pid}/ns/pid`),
      state: fields[0],
      group: Number(fields[2]),
    };
  } catch (error) {
    // A process that exits between two /proc reads reports ESRCH on the
    // second; it is gone either way.
    if (error.code === "ENOENT" || error.code === "ESRCH") return undefined;
    throw new Error(`cannot attest process ${pid}: ${error.message}`);
  }
};

export const sameProcess = (owner) => {
  if (!owner) return false;
  const current = processIdentity(owner.pid);
  return (
    current !== undefined &&
    current.start === owner.start &&
    current.boot === owner.boot &&
    current.namespace === owner.namespace
  );
};

const isDescendant = (owner) => {
  let current = processIdentity();
  const visited = new Set();
  while (current && !visited.has(current.pid)) {
    if (current.pid === owner.pid) return sameProcess(owner);
    visited.add(current.pid);
    current = current.parent > 0 ? processIdentity(current.parent) : undefined;
  }
  return false;
};

const groupsState = (directory, ownerToken) => {
  const path = resolve(directory, "processes");
  if (!existsSync(path)) return "abandoned";
  const self = processIdentity();
  const groups = readdirSync(path).map((name) => {
    if (!name.endsWith(".json"))
      throw new Error("incomplete child process record");
    return json(resolve(path, name));
  });
  for (const group of groups) {
    if (
      group.schema !== "midgard-child-group/v1" ||
      group.ownerToken !== ownerToken ||
      group.phase !== "running" ||
      !Number.isSafeInteger(group.pid) ||
      group.pid <= 0 ||
      group.namespace !== self.namespace ||
      !/^[a-f0-9-]{36}$/u.test(group.boot ?? "")
    )
      return "unknown";
    if (group.boot !== self.boot) continue;
    if (!HAS_PROC) {
      const ps = spawnSync("ps", ["-axo", "pgid=,stat="], {
        encoding: "utf8",
        timeout: 5_000,
      });
      if (ps.error || ps.status !== 0) return "unknown";
      for (const row of ps.stdout.split("\n")) {
        const match = /^\s*(\d+)\s+(\S+)/u.exec(row);
        if (match && Number(match[1]) === group.pid && match[2][0] !== "Z")
          return "owned";
      }
      continue;
    }
    for (const pid of readdirSync("/proc").filter((name) =>
      /^\d+$/u.test(name),
    )) {
      try {
        const stat = readFileSync(`/proc/${pid}/stat`, "utf8");
        const fields = stat.slice(stat.lastIndexOf(")") + 2).split(" ");
        if (Number(fields[2]) === group.pid && fields[0] !== "Z")
          return "owned";
      } catch (error) {
        // A process that ends between the open and the read gives ESRCH.
        if (error.code !== "ENOENT" && error.code !== "ESRCH") return "unknown";
      }
    }
  }
  return "abandoned";
};

const ownerState = (record, directory) => {
  const owner = record.owner;
  if (
    !owner ||
    !Number.isSafeInteger(owner.pid) ||
    owner.pid <= 0 ||
    typeof owner.start !== "string" ||
    owner.start.length === 0 ||
    (HAS_PROC && !/^\d+$/u.test(owner.start)) ||
    !/^[a-f0-9-]{36}$/u.test(owner.boot ?? "")
  )
    return "unknown";
  const self = processIdentity();
  if (owner.boot !== self.boot) return "abandoned";
  if (owner.namespace !== self.namespace) return "unknown";
  const current = processIdentity(owner.pid);
  if (sameProcess(owner) && current.state !== "Z") return "owned";
  return groupsState(directory, record.token);
};

// Record launches before spawn, closing the owner-death gap. An unfinished
// launch or an invisible PID namespace is unknown and cannot be reclaimed.
export const registerOwnedLaunch = (env) => {
  const tokens = env.MIDGARD_CONTRIB_RESOURCE_TOKENS?.split(",") ?? [];
  const records = [];
  const self = processIdentity();
  try {
    for (const name of readdirSync(resourceDirectory()).filter((name) =>
      name.endsWith(".lease"),
    )) {
      const directory = resolve(resourceDirectory(), name);
      let owner;
      try {
        owner = json(resolve(directory, "owner.json"));
      } catch (error) {
        if (error.code === "ENOENT") continue;
        throw error;
      }
      if (!tokens.includes(owner.token)) continue;
      if (!isDescendant(owner.owner))
        throw new Error("cannot attest inherited launch ownership");
      const path = resolve(directory, "processes", `${randomUUID()}.json`);
      const record = {
        schema: "midgard-child-group/v1",
        phase: "pending",
        ownerToken: owner.token,
        boot: self.boot,
        namespace: self.namespace,
      };
      atomicJson(path, record);
      records.push({ path, record });
    }
  } catch (error) {
    for (const { path } of records) unlinkSync(path);
    throw error;
  }
  return {
    attach: (pid) => {
      for (const entry of records) {
        entry.record = {
          ...entry.record,
          phase: "running",
          pid,
          start: processIdentity(pid)?.start,
        };
        atomicJson(entry.path, entry.record);
      }
    },
    joined: () => {
      for (const entry of records) {
        if (json(entry.path).ownerToken !== entry.record.ownerToken)
          throw new Error("child process record ownership changed");
        unlinkSync(entry.path);
      }
    },
  };
};

export const listResources = () =>
  readdirSync(resourceDirectory())
    .filter((name) => name.endsWith(".lease"))
    .map((name) => {
      const path = resolve(resourceDirectory(), name);
      try {
        const record = json(resolve(path, "owner.json"));
        return {
          ...record,
          path,
          state: ownerState(record, path),
        };
      } catch (error) {
        return { path, state: "unknown", reason: error.message };
      }
    });

// Say who is in the way once a wait stops looking like a moment's delay.
const WAIT_NOTICE_MS = 5_000;
// How often a waiter looks at the lease it waits on.
const TAKEOVER_INTERVAL_MS = 1_000;

// The record of the abandoned lease this removed, or undefined when the lease
// is live, unobservable, half-written, or released or taken by someone else
// in the meantime: each of those is waited for.
const takeOver = (resource) => {
  try {
    return reclaimResource(resource);
  } catch {
    return undefined;
  }
};

const holder = (directory) => {
  try {
    const record = json(resolve(directory, "owner.json"));
    let command = "";
    try {
      const argv = readFileSync(
        `/proc/${String(record.owner.pid)}/cmdline`,
        "utf8",
      );
      command = ` running \`${argv.split("\0").join(" ").trim().slice(0, 160)}\``;
    } catch {
      // The process is gone, or this system has no /proc.
    }
    const minutes = (Date.now() - Date.parse(record.createdAt)) / 60_000;
    return `held for ${minutes.toFixed(1)} min by pid ${String(record.owner?.pid)}${command} (${ownerState(record, directory)})`;
  } catch {
    return "its owner has not recorded itself";
  }
};

export const withResource = async (
  resource,
  action,
  // A cold recursive workspace build can legitimately queue behind several
  // admitted compilers. Keep admission bounded by the process deadline, not
  // a two-minute timeout that aborts otherwise healthy parallel pnpm builds.
  { signal, timeoutMs = 1_800_000, env = process.env } = {},
) => {
  const directory = resolve(resourceDirectory(), `${sha256(resource)}.lease`);
  const inherited = env.MIDGARD_CONTRIB_RESOURCE_TOKENS?.split(",") ?? [];
  try {
    const owner = json(resolve(directory, "owner.json"));
    if (inherited.includes(owner.token) && isDescendant(owner.owner))
      return action(env);
  } catch (error) {
    if (error.code !== "ENOENT") throw error;
  }
  const deadline = performance.now() + timeoutMs;
  let nextTakeover = 0;
  let nextNotice = performance.now() + WAIT_NOTICE_MS;
  const record = {
    schema: "midgard-resource/v1",
    resource,
    token: randomUUID(),
    owner: processIdentity(),
    root: realpathSync(process.cwd()),
    createdAt: new Date().toISOString(),
  };
  if (!record.owner)
    throw new Error(
      "resource ownership requires an attested Linux /proc process identity",
    );
  for (;;) {
    signal?.throwIfAborted();
    try {
      mkdirSync(directory, { mode: 0o700 });
      atomicJson(resolve(directory, "owner.json"), record);
      break;
    } catch (error) {
      if (error.code !== "EEXIST") throw error;
      // A killed owner cannot release its lease, so whoever waits on it takes
      // it over, under the test `resources reclaim` applies: a complete
      // record of a dead owner with no managed group left. An owner between
      // mkdir and its record write has no record yet and is waited for.
      if (performance.now() >= nextTakeover) {
        nextTakeover = performance.now() + TAKEOVER_INTERVAL_MS;
        const abandoned = takeOver(resource);
        if (abandoned !== undefined) {
          process.stderr.write(
            `contrib: took over the lease of ${resource}: its owner, pid ${String(abandoned.owner.pid)}, is gone\n`,
          );
          continue;
        }
      }
      if (performance.now() >= deadline)
        throw new Error(
          `resource busy: ${resource}: ${holder(directory)}; node scripts/contrib.mjs resources list shows every lease`,
        );
      if (performance.now() >= nextNotice) {
        nextNotice = performance.now() + 60_000;
        process.stderr.write(
          `contrib: waiting for ${resource}, ${holder(directory)}\n`,
        );
      }
      await delay(100, undefined, { signal });
    }
  }
  try {
    return await action({
      ...env,
      MIDGARD_CONTRIB_RESOURCE_TOKENS: [...inherited, record.token].join(","),
    });
  } finally {
    const current = json(resolve(directory, "owner.json"));
    if (current.token !== record.token || !sameProcess(current.owner))
      throw new Error(`resource owner changed: ${resource}; refusing cleanup`);
    if (groupsState(directory, record.token) !== "abandoned")
      throw new Error(
        `resource has unjoined child processes: ${resource}; refusing cleanup`,
      );
    rmSync(directory, { recursive: true });
  }
};

// Removes the lease of a fully recorded dead owner with no managed group left
// and returns its record. Any other lease is refused.
export const reclaimResource = (resource) => {
  const directory = resolve(resourceDirectory(), `${sha256(resource)}.lease`);
  const descriptor = openSync(directory, "r");
  const bound = HAS_PROC ? `/proc/self/fd/${descriptor}` : directory;
  try {
    const owner = json(resolve(bound, "owner.json"));
    const state = ownerState(owner, bound);
    if (owner.resource !== resource || state !== "abandoned")
      throw new Error(
        `refusing reclaim of live, unobservable or mismatched resource ${resource} (${state})`,
      );
    if (
      readdirSync(bound).some(
        (name) => !["owner.json", "processes"].includes(name),
      )
    )
      throw new Error("unknown lease contents; refusing reclaim");
    if (existsSync(resolve(bound, "processes"))) {
      for (const name of readdirSync(resolve(bound, "processes")))
        unlinkSync(resolve(bound, "processes", name));
      rmdirSync(resolve(bound, "processes"));
    }
    unlinkSync(resolve(bound, "owner.json"));
    rmdirSync(directory);
    return owner;
  } finally {
    closeSync(descriptor);
  }
};
