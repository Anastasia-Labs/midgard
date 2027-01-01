import { setImmediate } from "node:timers/promises";

import { headerEventCount } from "@al-ft/midgard-sdk/core";

import { openStep, stepEffects } from "./event-ledger.steps.js";
import {
  type Ledger,
  ledgerAt,
  type LedgerMutation,
  ledgerReads,
} from "./ledger-store/index.js";
import { LedgerValue } from "./ledger-store/ledger.js";
import { LedgerScratch } from "./ledger-store/scratch.js";
import type { TransitionTraceReconstruction } from "./transition-trace/reconstruct.transition-trace-reconstruction.js";

// Bound the descriptor batch, the synchronous event-log encoder and output
// reads. 2,048 outputs of up to 16 KiB fit one native response.
const OUTPUT_PAGE = 2_048;
const LOG_PAGE = 2 * 1024 * 1024;

/** The step's *pre*-state holds the key iff created < step <= spent. */
type Lifetime = { created: number; spent: number; output?: Buffer };

/**
 * For ordinary valid transaction runs, check every link against one native
 * fork and index only the keys that change. A refusal, a reused out-ref or
 * an unrepresentable output leaves the original ordered walk to say exactly
 * which prefix is usable. No speculative result escapes a partial pass.
 */
export const normalEventLedgers = async (
  current: TransitionTraceReconstruction,
  predecessor: Ledger,
) => {
  const count = current.transitionTrace.length;
  if (
    !(predecessor instanceof LedgerValue) ||
    !(predecessor.owner instanceof LedgerScratch) ||
    !predecessor.owner.managesOutputs ||
    count === 0 ||
    count !== current.transactions.length ||
    count !== current.sourceEvents.length ||
    BigInt(count) !== headerEventCount(current.header)
  )
    return;
  await predecessor.beforeAccess();
  if (predecessor.overlay !== undefined) return;
  const owner = predecessor.owner;
  const revision = owner.revision;
  const fresh = () => revision === owner.revision;
  const lifetimes = new Map<string, Lifetime>();
  const initial: string[] = [];
  let lastYield = performance.now();
  async function* batches() {
    let previous = predecessor.root;
    let batch: LedgerMutation[][] = [];
    let bytes = 0;
    for (let i = 0; i < count; i++) {
      if (performance.now() - lastYield >= 8) {
        await setImmediate();
        lastYield = performance.now();
      }
      // Only this phase is admitted, so no phase ordering ambiguity.
      let effects;
      try {
        const { step, event } = openStep(current, i, previous);
        if (
          event.phase !== "L2Transaction" ||
          event.entry.validity !== "TxIsValid"
        )
          return;
        previous = step.post_utxos_root;
        effects = stepEffects(event, i);
      } catch {
        // A malformed later event must not refuse an earlier request.
        return;
      }
      const mutations: LedgerMutation[] = [];
      bytes += 4;
      for (const { key } of effects.spends) {
        const known = lifetimes.get(key);
        if (known === undefined) {
          lifetimes.set(key, { created: -1, spent: i });
          initial.push(key);
        } else {
          if (known.spent !== count) return;
          known.spent = i;
        }
        const outRef = Buffer.from(key, "hex");
        mutations.push({ type: "delete", outRef });
        bytes += 7 + outRef.length;
      }
      for (const output of effects.outputs) {
        const key = output.outRef.toString("hex");
        // Also excludes a spend and re-creation in the same step. The
        // ordinary walk checks insertions against the pre-state.
        if (lifetimes.has(key)) return;
        lifetimes.set(key, { created: i, spent: count, output: output.output });
        mutations.push({ type: "insert", ...output });
        bytes += 7 + output.outRef.length + output.output.length;
      }
      batch.push(mutations);
      if (bytes >= LOG_PAGE || batch.length >= OUTPUT_PAGE) {
        yield batch;
        batch = [];
        bytes = 0;
      }
    }
    if (batch.length !== 0) yield batch;
  }
  const roots = await LedgerScratch.eventRoots(
    owner,
    predecessor.root,
    batches(),
  );
  if (roots?.length !== count) return;
  for (let i = 0; i < count; i++)
    if (roots[i] !== current.transitionTrace[i]?.value.post_utxos_root) return;

  // Native delete and insert enforce membership and absence respectively.
  // Fetch the full bytes of every consumed predecessor output exactly once.
  for (let i = 0; i < initial.length; i += OUTPUT_PAGE) {
    const page = initial.slice(i, i + OUTPUT_PAGE);
    const outputs = await predecessor.readOutputs(page);
    for (let j = 0; j < page.length; j++) {
      const output = outputs[j];
      if (output === undefined) return;
      lifetimes.get(page[j]!)!.output = output;
    }
  }
  return {
    fresh,
    /** Point reads use the authenticated lifetimes. Trie operations and
     * proofs ask the original walk to materialize this exact prefix. */
    before: async (index: number, materialize: () => Promise<Ledger>) => {
      // The point-only route may answer thousands of requests without I/O.
      if (performance.now() - lastYield >= 8) {
        await setImmediate();
        lastYield = performance.now();
      }

      let pending: Promise<Ledger> | undefined;
      const full = () => (pending ??= materialize());
      return ledgerAt(roots[index - 1]!, {
        node: async (hash) => ledgerReads(await full()).node(hash),
        readMembership: async (_, keys) => {
          const hex = keys.map((key) => key.toString("hex"));
          if (!fresh()) {
            const read = await (await full()).read(keys);
            return Uint8Array.from(hex, (key) =>
              Number(read.get(key)?.output !== undefined),
            );
          }
          const unknown = hex.filter((key) => !lifetimes.has(key));
          const held =
            unknown.length === 0
              ? undefined
              : new Set(await predecessor.held(unknown));
          return Uint8Array.from(hex, (key) => {
            const known = lifetimes.get(key);
            return Number(
              known === undefined
                ? held?.has(key) === true
                : known.created < index && index <= known.spent,
            );
          });
        },
        outputs: async (keys) => {
          if (!fresh()) return ledgerReads(await full()).outputs(keys);
          const unknown = keys.filter((key) => !lifetimes.has(key));
          const prior =
            unknown.length === 0 ? [] : await predecessor.readOutputs(unknown);
          let next = 0;
          return keys.map((key) => {
            const known = lifetimes.get(key);
            if (known === undefined) return prior[next++];
            return known.created < index && index <= known.spent
              ? Buffer.from(known.output!)
              : undefined;
          });
        },
      });
    },
  };
};
