import { Proof, Store, Trie } from "@aiken-lang/merkle-patricia-forestry";
import { Effect, Option } from "effect";

import { MpfError } from "./errors.js";
import {
  MPF_EMPTY_ROOT,
  MPF_EMPTY_ROOT_HEX,
  MPF_INTERNAL_NULL_ROOT,
  MPF_INTERNAL_NULL_ROOT_HEX,
  ROOT_KEY,
} from "./store-primitives.js";
import {
  type MpfBatchOp,
  type MpfProof,
  type MpfSerializableValue,
  type MpfStoredValue,
} from "./types.js";

/**
 * Minimal in-memory `Store` backing scratch `Trie` instances (PHAS proofs,
 * protocol-init catalogue roots, and reference/test helpers). Durable ledger
 * storage lives in `@al-ft/midgard-mpf-native` (`architecture-g-owner`).
 */
class ScratchMpfStore extends Store {
  private readonly nodes = new Map<string, MpfStoredValue>();
  private currentRoot: Buffer = Buffer.from(MPF_EMPTY_ROOT);

  constructor() {
    super(undefined);
  }

  private storageKey(key: unknown): string {
    if (typeof key === "string") return key;
    if (Buffer.isBuffer(key)) return key.toString("hex");
    if (key instanceof Uint8Array) return Buffer.from(key).toString("hex");
    return String(key);
  }

  override async ready(): Promise<void> {}

  override async batch<T>(callback: () => Promise<T>): Promise<T> {
    return await callback();
  }

  override async get(
    key: unknown,
    deserialise: (key: unknown, value: unknown, store: Store) => unknown,
  ): Promise<unknown> {
    const k = this.storageKey(key);
    const value =
      k === ROOT_KEY ? this.currentRoot.toString("hex") : this.nodes.get(k);
    return await deserialise(key, value, this);
  }

  override async put(key: unknown, value: MpfSerializableValue): Promise<void> {
    const k = this.storageKey(key);
    const raw = value.serialise();
    if (k === ROOT_KEY) {
      this.currentRoot = Buffer.from(
        typeof raw === "string" && raw !== MPF_INTERNAL_NULL_ROOT_HEX
          ? raw
          : MPF_EMPTY_ROOT_HEX,
        "hex",
      );
      return;
    }
    this.nodes.set(k, raw);
  }

  override async del(): Promise<void> {
    // Retain historical nodes in memory so resetToRoot can roll back a failed batch.
  }

  setRoot(root: Buffer): void {
    this.currentRoot = Buffer.from(
      root.equals(MPF_INTERNAL_NULL_ROOT) ? MPF_EMPTY_ROOT : root,
    );
  }
}

export class MidgardMpf {
  public readonly trie: Trie;
  public readonly trieName: string;
  private readonly store: ScratchMpfStore;

  private constructor(trie: Trie, trieName: string, store: ScratchMpfStore) {
    this.trie = trie;
    this.trieName = trieName;
    this.store = store;
  }

  public static createScratch(
    trieName: string,
  ): Effect.Effect<MidgardMpf, MpfError> {
    return Effect.try({
      try: () => {
        const store = new ScratchMpfStore();
        return new MidgardMpf(new Trie(store), trieName, store);
      },
      catch: (e) => MpfError.create(trieName, e),
    });
  }

  public static createScratchFromList(
    trieName: string,
    entries: readonly { readonly key: Buffer; readonly value: Buffer }[],
  ): Effect.Effect<MidgardMpf, MpfError> {
    return Effect.gen(function* () {
      const store = new ScratchMpfStore();
      const trie = yield* Effect.tryPromise({
        try: () =>
          Trie.fromList(
            entries.map(({ key, value }) => ({
              key: Buffer.from(key),
              value: Buffer.from(value),
            })),
            store,
          ),
        catch: (e) => MpfError.create(trieName, e),
      });
      return new MidgardMpf(trie, trieName, store);
    });
  }

  public root(): Effect.Effect<Buffer, MpfError> {
    return Effect.try({
      try: () => {
        const raw = Buffer.from(this.trie.hash ?? MPF_EMPTY_ROOT);
        return raw.equals(MPF_INTERNAL_NULL_ROOT)
          ? Buffer.from(MPF_EMPTY_ROOT)
          : raw;
      },
      catch: (cause) => MpfError.get(this.trieName, cause),
    });
  }

  public rootHex(): Effect.Effect<string, MpfError> {
    return this.root().pipe(Effect.map((root) => root.toString("hex")));
  }

  public rootIsEmpty(): Effect.Effect<boolean, MpfError> {
    return this.root().pipe(Effect.map((root) => root.equals(MPF_EMPTY_ROOT)));
  }

  public get(key: Buffer): Effect.Effect<Option.Option<Buffer>, MpfError> {
    const trieName = this.trieName;
    return Effect.tryPromise({
      try: () => this.trie.get(key),
      catch: (e) => MpfError.get(trieName, e),
    }).pipe(
      Effect.map((value) =>
        value === null || value === undefined
          ? Option.none()
          : Option.some(Buffer.from(value)),
      ),
    );
  }

  public insert(key: Buffer, value: Buffer): Effect.Effect<void, MpfError> {
    const trieName = this.trieName;
    return Effect.tryPromise({
      try: () => this.trie.insert(key, value),
      catch: (e) => MpfError.insert(trieName, e),
    });
  }

  public delete(key: Buffer): Effect.Effect<void, MpfError> {
    const trieName = this.trieName;
    return Effect.tryPromise({
      try: () => this.trie.delete(key),
      catch: (e) => MpfError.delete(trieName, e),
    });
  }

  public applyBatch(
    ops: readonly MpfBatchOp[],
  ): Effect.Effect<Buffer, MpfError> {
    return Effect.gen(this, function* () {
      const rootBefore = yield* this.root();
      yield* Effect.gen(this, function* () {
        for (const op of ops) {
          if (op.type === "insert") {
            yield* this.insert(op.key, op.value);
          } else {
            yield* this.delete(op.key);
          }
        }
      }).pipe(
        Effect.catchAll((error) =>
          this.resetToRoot(rootBefore).pipe(
            Effect.flatMap(() => Effect.fail(error)),
          ),
        ),
      );
      return yield* this.root();
    }).pipe(
      Effect.mapError((cause) =>
        cause instanceof MpfError
          ? cause
          : MpfError.batch(this.trieName, cause),
      ),
    );
  }

  public prove(key: Buffer): Effect.Effect<MpfProof, MpfError> {
    const trieName = this.trieName;
    return Effect.tryPromise({
      try: () => this.trie.prove(key),
      catch: (e) => MpfError.prove(trieName, e),
    }).pipe(
      Effect.map((proof: Proof) => ({
        key: Buffer.from(key),
        proof,
        cbor: proof.toCBOR(),
        json: proof.toJSON(),
        aiken: proof.toAiken(),
      })),
    );
  }

  public verify(
    proof:
      | MpfProof
      | Proof
      | { readonly verify: (includingItem?: boolean) => Buffer },
    includingItem: boolean,
  ): Effect.Effect<Buffer, MpfError> {
    return Effect.try({
      try: () => {
        const proofObject = "proof" in proof ? proof.proof : proof;
        const verifiedRoot = proofObject.verify(includingItem);
        if (verifiedRoot === null || verifiedRoot === undefined) {
          return Buffer.from(MPF_EMPTY_ROOT);
        }
        const normalizedRoot = Buffer.from(verifiedRoot);
        return normalizedRoot.equals(MPF_INTERNAL_NULL_ROOT)
          ? Buffer.from(MPF_EMPTY_ROOT)
          : normalizedRoot;
      },
      catch: (e) => MpfError.verify(this.trieName, e),
    });
  }

  public resetToRoot(root: Buffer): Effect.Effect<void, MpfError> {
    return Effect.gen(this, function* () {
      const normalized = root.equals(MPF_INTERNAL_NULL_ROOT)
        ? Buffer.from(MPF_EMPTY_ROOT)
        : Buffer.from(root);
      this.store.setRoot(normalized);
      const trie = yield* Effect.tryPromise({
        try: async () =>
          normalized.equals(MPF_EMPTY_ROOT)
            ? new Trie(this.store)
            : await Trie.load(this.store),
        catch: (e) => MpfError.create(this.trieName, e),
      });
      Object.assign(this, { trie });
    });
  }

  public resetToEmpty(): Effect.Effect<void, MpfError> {
    return this.resetToRoot(MPF_EMPTY_ROOT);
  }

  public close(): Effect.Effect<void, MpfError> {
    return Effect.void;
  }
}
