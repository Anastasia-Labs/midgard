import type { FactStore } from "../store/fact-store.js";

const NUMERIC_STRING = /^-?\d+$/u;

const canonical = (value: unknown): unknown => {
  if (Array.isArray(value))
    return value.map((item) =>
      Buffer.isBuffer(item)
        ? item.toString("hex")
        : item instanceof Uint8Array
          ? Buffer.from(item.buffer, item.byteOffset, item.byteLength).toString(
              "hex",
            )
          : canonical(item),
    );
  if (value !== null && typeof value === "object" && !Buffer.isBuffer(value))
    return Object.fromEntries(
      Object.entries(value as Record<string, unknown>)
        .sort(([a], [b]) => (a < b ? -1 : a > b ? 1 : 0))
        .map(([key, item]) => [key, canonical(item)]),
    );
  return value;
};

/** Normalises a column value to canonical JSON text so Postgres and SQLite rows compare equal. */
const encodeNormalised = (value: unknown): string => {
  if (value === null || value === undefined) return "null";
  if (typeof value === "number")
    return Number.isFinite(value) ? String(value) : "null";
  if (typeof value === "boolean") return value ? "1" : "0";
  if (typeof value === "bigint") return String(Number(value));
  if (Buffer.isBuffer(value)) return `"${value.toString("hex")}"`;
  if (value instanceof Uint8Array)
    return `"${Buffer.from(value.buffer, value.byteOffset, value.byteLength).toString("hex")}"`;
  if (typeof value === "string") {
    if (value.length > 0 && value.length < 16 && NUMERIC_STRING.test(value))
      return String(Number(value));
    const first = value.charCodeAt(0);
    if (first === 123 || first === 91)
      return JSON.stringify(canonical(JSON.parse(value) as unknown));
    return JSON.stringify(value);
  }
  return JSON.stringify(canonical(value));
};

const encodeRows = (rows: readonly Record<string, unknown>[]): string[] => {
  if (rows.length === 0) return [];
  const keys = Object.keys(rows[0]!).sort();
  const prefixes = keys.map(
    (key, index) => `${index === 0 ? "{" : ","}${JSON.stringify(key)}:`,
  );
  const out = new Array<string>(rows.length);
  for (let r = 0; r < rows.length; r += 1) {
    const row = rows[r]!;
    let text = "";
    for (let k = 0; k < keys.length; k += 1) {
      text += prefixes[k]! + encodeNormalised(row[keys[k]!]);
    }
    out[r] = `${text}}`;
  }
  return out.sort();
};

export type StoreDump = Readonly<Record<string, readonly string[]>>;

const FACT_QUERIES: Readonly<Record<string, string>> = {
  l1_blocks: "SELECT * FROM l1_blocks",
  l1_txs: "SELECT * FROM l1_txs",
  l1_tx_mint_policies: "SELECT * FROM l1_tx_mint_policies",
  l1_outputs: "SELECT * FROM l1_outputs",
  l1_output_assets: "SELECT * FROM l1_output_assets",
  // Class C is not rewound: compare only what retained rows reference.
  l1_scripts:
    "SELECT * FROM l1_scripts s WHERE EXISTS (SELECT 1 FROM l1_outputs o WHERE o.script_ref_hash = s.script_hash)",
  l1_event_keys: "SELECT * FROM l1_event_keys",
  l1_protocol_init: "SELECT * FROM l1_protocol_init",
  // The generation and the rollback log are history, not chain state.
  l1_follower_cursor:
    "SELECT slot, hash, height, origin_slot, origin_hash FROM l1_follower_cursor",
};

/**
 * Every fact table and every registered temporal table, as sorted canonical
 * row strings. `where` optionally restricts tables to a window (prune runs).
 */
export const dumpStore = async (
  store: FactStore,
  queries: Readonly<Record<string, string>> = FACT_QUERIES,
): Promise<StoreDump> =>
  store.transaction("read", async (tx) => {
    const dump: Record<string, string[]> = {};
    const all: Record<string, string> = { ...queries };
    for (const table of store.registry.tables)
      if (all[table.name] === undefined)
        all[table.name] = `SELECT * FROM ${table.name}`;
    const entries = Object.entries(all);
    const results = await Promise.all(entries.map(([, sql]) => tx.query(sql)));
    for (let i = 0; i < entries.length; i += 1)
      dump[entries[i]![0]] = encodeRows(results[i]!);
    return dump;
  });

/** The first table that differs, with a short sample, or null when equal. */
export const diffDumps = (
  actual: StoreDump,
  expected: StoreDump,
): string | null => {
  for (const table of Object.keys(expected).sort()) {
    const left = actual[table] ?? [];
    const right = expected[table] ?? [];
    if (
      left.length === right.length &&
      left.every((row, i) => row === right[i])
    )
      continue;
    const rightSet = new Set(right);
    const leftSet = new Set(left);
    const extra = left.filter((row) => !rightSet.has(row)).slice(0, 2);
    const missing = right.filter((row) => !leftSet.has(row)).slice(0, 2);
    return `${table}: ${left.length} rows vs ${right.length} expected; extra ${JSON.stringify(extra)}; missing ${JSON.stringify(missing)}`;
  }
  return null;
};

export { FACT_QUERIES };
