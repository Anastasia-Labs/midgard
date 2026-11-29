import { createHash } from "node:crypto";
import {
  mkdtemp,
  readFile,
  realpath,
  rename,
  rm,
  writeFile,
} from "node:fs/promises";
import { join } from "node:path";
import { fileURLToPath } from "node:url";

import { closeSharedL1NodeTransports } from "@al-ft/l1-node-transport";
import { writeFakeSidecar } from "@al-ft/l1-node-transport/testing/fake-sidecar";
import { CML } from "@lucid-evolution/lucid";
import { vi } from "vitest";

import {
  verifyWatcherUserEventScriptBinding,
  type WatcherUserEventScriptBinding,
} from "../../src/runtime/deployment-identity.verify-watcher-user-event-script-binding.js";
import {
  type LedgerProtocolParameterOverrides,
  ledgerProtocolParameters,
} from "./ledger-protocol-parameters.js";
import {
  buildBlock,
  type OriginDeployment,
  type SyntheticNativeQuery,
  type SyntheticNativeTip,
  type SyntheticUserEventOriginFixture,
} from "./user-event-origin-fixture.build-block.js";
import {
  blueprintBytes,
  type Creating,
  GENESIS_BYTES,
  makeConfig,
  makeOriginDeployment,
  originInitialization,
  pointAt,
  type SyntheticUserEventBlock,
  withFixtureCml,
} from "./user-event-origin-fixture.make-config.js";

const nativeHandlerModule = fileURLToPath(
  new URL("./user-event-origin-fixture.native-handler.mjs", import.meta.url),
);

export const createSyntheticUserEventOriginFixture = async (
  options: Readonly<{
    nativeTipBaseDepth?: number;
    nativeTipMode?: "query_counter" | "controlled";
    blockSlotInterval?: number;
    ruleBundleCommitment?: string;
    /**
     * When given, the native node answers the `protocol_params` ledger
     * query with these parameters (the follower's funding read).
     */
    nodeProtocolParameters?: LedgerProtocolParameterOverrides;
    /** Exact accepted transactions and identity from a live emulator deployment. */
    published?: Readonly<{
      deployment: OriginDeployment;
      transactionCbor: string;
      inclusionSlot?: number;
      creatingTransactions: readonly Readonly<{ transactionCbor: string }>[];
    }>;
  }> = {},
): Promise<SyntheticUserEventOriginFixture> => {
  const nativeTipBaseDepth = options.nativeTipBaseDepth ?? 3000;
  const blockSlotInterval = options.blockSlotInterval ?? 1;
  if (
    !Number.isSafeInteger(blockSlotInterval) ||
    blockSlotInterval < 1 ||
    blockSlotInterval > 60
  ) {
    throw new Error("Synthetic block slot interval is outside fixture bounds");
  }
  const nativeTipMode = options.nativeTipMode ?? "query_counter";
  if (nativeTipMode !== "query_counter" && nativeTipMode !== "controlled")
    throw new Error("Unknown synthetic native tip mode");
  if (
    !Number.isSafeInteger(nativeTipBaseDepth) ||
    nativeTipBaseDepth < 30 ||
    nativeTipBaseDepth > 4000
  )
    throw new Error(
      "Synthetic native tip base depth is outside fixture bounds",
    );
  // The transport binary path must be canonical.
  const dir = await realpath(
    await mkdtemp(join("/var/tmp", "synthetic-user-event-origin-")),
  );
  const nodeConfig = join(dir, "node.json");
  const genesisConfig = join(dir, "genesis.json");
  const binaryPath = join(dir, "node-transport");
  const registryPath = join(dir, "blocks.json");
  const counterPath = join(dir, "counter");
  const tipPath = join(dir, "tip.json");
  const controlPath = join(dir, "native-control.json");
  const queryLogPath = join(dir, "native-queries.jsonl");
  const ledgerPath = join(dir, "ledger-outputs.json");
  await writeFile(genesisConfig, GENESIS_BYTES);
  await writeFile(
    nodeConfig,
    JSON.stringify({ ShelleyGenesisFile: genesisConfig }),
  );
  await writeFile(counterPath, "0");
  await writeFile(queryLogPath, "");
  const deployment =
    options.published?.deployment ??
    (await makeOriginDeployment(options.ruleBundleCommitment));
  const deploymentIdentity = deployment.result;
  const scriptBinding: WatcherUserEventScriptBinding =
    verifyWatcherUserEventScriptBinding({
      deploymentIdentity,
      blueprintBytes,
    });
  const watcherConfig = makeConfig(nodeConfig);
  const blocks: SyntheticUserEventBlock[] = [];
  const creating: Creating[] = [];
  const creatingByHash = new Map<string, Creating>();
  const closed: (() => Promise<void>)[] = [];
  // The node's ledger, for `utxo_by_address`: the outputs the initialization
  // frames leave unspent, and each native block's spends and outputs.
  type LedgerOutput = Readonly<{
    outRef: string;
    address: string;
    cbor: string;
  }>;
  const ledger = {
    preOrigin: new Map<string, LedgerOutput>(),
    blocks: {} as Record<string, { spent: string[]; created: LedgerOutput[] }>,
  };
  let initializing = true;
  const initialization = options.published ?? (await originInitialization());
  const initializationTransaction = CML.Transaction.from_cbor_hex(
    initialization.transactionCbor,
  );
  const initialSlot =
    options.published?.inclusionSlot === undefined
      ? initializationTransaction.body().validity_interval_start()! + 1n
      : BigInt(options.published.inclusionSlot) + 1n;
  const seededReferenceSpan =
    2n * BigInt(initialization.creatingTransactions.length);
  const anchorSlot = initialSlot - 3n;
  const latestReferenceStartSlot = anchorSlot - seededReferenceSpan;
  if (latestReferenceStartSlot < 0n) {
    await rm(dir, { recursive: true, force: true });
    throw new Error(
      "Synthetic initialization has insufficient prior slots for its creating transactions",
    );
  }
  // Reference-only prehistory must precede Init in both coordinates. A fixed
  // native height of 100 placed later seeded references after live proof blocks.
  const referenceStartSlot =
    latestReferenceStartSlot < 100n ? latestReferenceStartSlot : 100n;
  const anchorHeight = seededReferenceSpan + 1n;
  const anchor = pointAt(
    "ab".repeat(32),
    anchorHeight > 100n ? anchorHeight : 100n,
    anchorSlot,
  );
  const emptyParent = buildBlock([], anchor);
  blocks.push(emptyParent);
  const activationBlock = buildBlock(
    [initialization.transactionCbor],
    emptyParent.point,
  );
  blocks.push(activationBlock);
  const emptySuccessorBlock = buildBlock([], activationBlock.point);
  blocks.push(emptySuccessorBlock);
  type StreamCommand =
    | Readonly<{ kind: "rollback"; point: SyntheticNativeTip | "origin" }>
    | Readonly<{ kind: "exit"; exitCode: number }>;
  const control: {
    mode: "query_counter" | "controlled";
    tip: SyntheticNativeTip;
    commands: StreamCommand[];
    closed: boolean;
    canonicalBranchSelected: boolean;
    exactQueriesHeld: boolean;
  } = {
    canonicalBranchSelected: false,
    exactQueriesHeld: false,
    mode: nativeTipMode,
    tip: {
      blockHash: createHash("sha256")
        .update("synthetic-controlled-tip")
        .digest("hex"),
      blockNo: (
        BigInt(emptySuccessorBlock.point.blockNo) + BigInt(nativeTipBaseDepth)
      ).toString(),
      slot: (
        BigInt(emptySuccessorBlock.point.slot) +
        BigInt(Math.max(600, nativeTipBaseDepth))
      ).toString(),
    },
    commands: [],
    closed: false,
  };
  const writeAtomic = async (path: string, value: unknown) => {
    const temporary = `${path}.next`;
    await writeFile(temporary, JSON.stringify(value));
    await rename(temporary, path);
  };
  const persistControl = () => writeAtomic(controlPath, control);
  await persistControl();
  if (nativeTipMode === "query_counter")
    await writeAtomic(tipPath, { kind: "point", ...control.tip });
  let controlWrites: Promise<void> = Promise.resolve();
  const changeControl = <T>(change: () => Promise<T>): Promise<T> => {
    const result = controlWrites.then(async () => {
      if (control.closed) throw new Error("Synthetic native fixture is closed");
      return await change();
    });
    controlWrites = result.then(
      () => undefined,
      () => undefined,
    );
    return result;
  };
  const registerCreating = (
    transactionCbor: string,
    knownBlock?: SyntheticUserEventBlock,
  ) => {
    withFixtureCml((own) => {
      const transaction = own(CML.Transaction.from_cbor_hex(transactionCbor));
      const body = own(transaction.body());
      const txHash = own(CML.hash_transaction(body)).to_hex();
      if (creatingByHash.has(txHash)) return;
      const position = BigInt(creating.length);
      const creatingPoint =
        knownBlock?.point ??
        pointAt(
          createHash("sha256")
            .update(`synthetic-reference-child-${txHash}`)
            .digest("hex"),
          2n + position * 2n,
          referenceStartSlot + 1n + position * 2n,
        );
      const inputs = own(body.inputs());
      const inputOutRefs = Array.from({ length: inputs.len() }, (_, index) => {
        const input = own(inputs.get(index));
        return `${own(input.transaction_id()).to_hex()}#${input.index().toString()}`;
      });
      const bodyOutputs = own(body.outputs());
      const source: Creating = Object.freeze({ txHash, creatingPoint });
      creating.push(source);
      const created = Array.from({ length: bodyOutputs.len() }, (_, index) => {
        const output = own(bodyOutputs.get(index));
        return {
          outRef: `${txHash}#${index}`,
          address: Buffer.from(own(output.address()).to_raw_bytes()).toString(
            "hex",
          ),
          cbor: output.to_cbor_hex(),
        };
      });
      if (knownBlock !== undefined) {
        const entry = (ledger.blocks[knownBlock.point.blockHash] ??= {
          spent: [],
          created: [],
        });
        entry.spent.push(...inputOutRefs);
        entry.created.push(...created);
      } else if (initializing) {
        for (const outRef of inputOutRefs) ledger.preOrigin.delete(outRef);
        for (const output of created)
          ledger.preOrigin.set(output.outRef, output);
      }
      creatingByHash.set(txHash, source);
    });
  };
  for (const frame of initialization.creatingTransactions)
    registerCreating(frame.transactionCbor);
  initializing = false;
  registerCreating(initialization.transactionCbor, activationBlock);
  const persistBlocks = async () => {
    await writeAtomic(ledgerPath, {
      preOrigin: [...ledger.preOrigin.values()],
      blocks: ledger.blocks,
    });
    await writeAtomic(registryPath, blocks);
  };
  await persistBlocks();
  await writeFakeSidecar({
    path: binaryPath,
    handlerModule: nativeHandlerModule,
    options: {
      controlPath,
      registryPath,
      counterPath,
      tipPath,
      queryLogPath,
      ledgerPath,
      nativeTipBaseDepth,
      ...(options.nodeProtocolParameters === undefined
        ? {}
        : {
            protocolParametersHex: Buffer.from(
              ledgerProtocolParameters(options.nodeProtocolParameters),
            ).toString("hex"),
          }),
    },
  });
  const originalFetch = globalThis.fetch;
  vi.stubGlobal("fetch", async (url: string, init?: RequestInit) => {
    try {
      // Synthetic ledger time advances independently of the local HTTP
      // server's idle timers; do not reuse its idle test connections.
      const headers = new Headers(init?.headers);
      headers.set("connection", "close");
      return await originalFetch(url, { ...init, headers });
    } catch (cause) {
      const endpoint = new URL(url);
      throw new Error(
        `Fixture service request failed: ${init?.method ?? "GET"} ${endpoint.origin}${endpoint.pathname}`,
        { cause },
      );
    }
  });
  const makeBlock = async ({
    transactions,
    creatingBodies = [],
    parent,
    slot,
  }: Readonly<{
    transactions: readonly string[];
    creatingBodies?: readonly string[];
    parent?: SyntheticUserEventBlock;
    slot?: number;
  }>) =>
    changeControl(async () => {
      // Resolve the default parent under the same lock as insertion. Concurrent
      // callers must extend one chain rather than race into sibling blocks.
      const actualParent = parent ?? blocks.at(-1)!;
      const interval =
        slot === undefined
          ? BigInt(blockSlotInterval)
          : BigInt(slot) - BigInt(actualParent.point.slot);
      if (interval < 1n)
        throw new Error(
          "Synthetic block inclusion must follow its parent slot",
        );
      const block = buildBlock(transactions, actualParent.point, interval);
      blocks.push(block);
      for (const body of creatingBodies) {
        const transaction = CML.Transaction.new(
          CML.TransactionBody.from_cbor_hex(body),
          CML.TransactionWitnessSet.new(),
          true,
        );
        registerCreating(transaction.to_cbor_hex());
      }
      for (const cbor of transactions) registerCreating(cbor, block);
      await persistBlocks();
      return block;
    });
  const snapshotTip = (tip: SyntheticNativeTip): SyntheticNativeTip => {
    if (
      !/^[0-9a-f]{64}$/u.test(tip.blockHash) ||
      [tip.blockNo, tip.slot].some(
        (value) =>
          !/^(0|[1-9][0-9]*)$/u.test(value) ||
          BigInt(value) > 0xffffffffffffffffn,
      )
    )
      throw new Error("Synthetic native tip has invalid coordinates");
    return Object.freeze({
      blockHash: tip.blockHash,
      blockNo: tip.blockNo,
      slot: tip.slot,
    });
  };
  const requireControlledTip = () => {
    if (nativeTipMode !== "controlled")
      throw new Error("Synthetic native tip controls require controlled mode");
  };
  const setNativeTip = (tip: SyntheticNativeTip) => {
    requireControlledTip();
    const snapshot = snapshotTip(tip);
    return changeControl(async () => {
      control.tip = snapshot;
      await persistControl();
    });
  };
  const appendNativeBlock = ({
    transactions,
    slot,
  }: Readonly<{ transactions: readonly string[]; slot: number }>) => {
    requireControlledTip();
    if (!Number.isSafeInteger(slot) || slot < 0)
      throw new Error("Native inclusion slot is invalid");
    return changeControl(async () => {
      const parent = control.tip;
      const interval = BigInt(slot) - BigInt(parent.slot);
      if (interval < 1n)
        throw new Error("Native inclusion must follow the controlled tip slot");
      for (const cbor of transactions) {
        const body = CML.Transaction.from_cbor_hex(cbor).body();
        const start = body.validity_interval_start();
        const end = body.ttl();
        if (
          (start !== undefined && BigInt(slot) < start) ||
          (end !== undefined && BigInt(slot) >= end)
        )
          throw new Error(
            `Confirmed transaction ${CML.hash_transaction(body).to_hex()} is outside its validity interval at slot ${slot}`,
          );
      }
      const block = buildBlock(
        transactions,
        pointAt(parent.blockHash, BigInt(parent.blockNo), BigInt(parent.slot)),
        interval,
      );
      blocks.push(block);
      for (const cbor of transactions) registerCreating(cbor, block);
      await persistBlocks();
      control.tip = snapshotTip(block.point);
      await persistControl();
      return block;
    });
  };
  const growNativeTip = (count = 1, minimumFirstSlot?: number) => {
    requireControlledTip();
    if (!Number.isSafeInteger(count) || count < 1 || count > 4096)
      throw new Error("Synthetic native tip growth is outside fixture bounds");
    if (
      minimumFirstSlot !== undefined &&
      (!Number.isSafeInteger(minimumFirstSlot) || minimumFirstSlot < 0)
    )
      throw new Error("Synthetic minimum growth slot is invalid");
    return changeControl(async () => {
      const start = control.tip;
      snapshotTip({
        ...start,
        blockNo: (BigInt(start.blockNo) + BigInt(count)).toString(),
        slot: (
          BigInt(start.slot) + BigInt(count * blockSlotInterval)
        ).toString(),
      });
      let parentPoint = pointAt(
        start.blockHash,
        BigInt(start.blockNo),
        BigInt(start.slot),
      );
      for (let index = 0; index < count; index++) {
        const minimumInterval =
          index === 0 && minimumFirstSlot !== undefined
            ? BigInt(minimumFirstSlot) - BigInt(parentPoint.slot)
            : 0n;
        const next = buildBlock(
          [],
          parentPoint,
          minimumInterval > BigInt(blockSlotInterval)
            ? minimumInterval
            : BigInt(blockSlotInterval),
        );
        blocks.push(next);
        parentPoint = next.point;
      }
      const tip = snapshotTip(parentPoint);
      await persistBlocks();
      control.tip = tip;
      await persistControl();
      return tip;
    });
  };
  const appendStreamCommand = (command: StreamCommand) =>
    changeControl(async () => {
      if (control.commands.length >= 128)
        throw new Error("Synthetic native stream command limit exceeded");
      control.commands.push(command);
      await persistControl();
    });
  const selectCanonicalBranch = (tip: SyntheticNativeTip) =>
    changeControl(async () => {
      const retained = new Set<string>();
      let cursor = blocks.find(
        (block) => block.point.blockHash === tip.blockHash,
      );
      if (
        cursor === undefined ||
        cursor.point.blockNo !== tip.blockNo ||
        cursor.point.slot !== tip.slot
      )
        throw new Error("Canonical fixture branch tip is not registered");
      while (cursor !== undefined) {
        if (retained.has(cursor.point.blockHash))
          throw new Error("Canonical fixture branch is cyclic");
        retained.add(cursor.point.blockHash);
        cursor = blocks.find(
          (block) => block.point.blockHash === cursor!.parentPoint.blockHash,
        );
      }
      const removed = new Set(
        blocks
          .filter((block) => !retained.has(block.point.blockHash))
          .map((block) => block.point.blockHash),
      );
      blocks.splice(
        0,
        blocks.length,
        ...blocks.filter((block) => retained.has(block.point.blockHash)),
      );
      for (const row of creating)
        if (removed.has(row.creatingPoint.blockHash))
          creatingByHash.delete(row.txHash);
      creating.splice(
        0,
        creating.length,
        ...creating.filter((row) => !removed.has(row.creatingPoint.blockHash)),
      );
      control.canonicalBranchSelected = true;
      if (nativeTipMode === "controlled") control.tip = snapshotTip(tip);
      await persistBlocks();
      await persistControl();
    });
  const rollbackNativeStream = (point: SyntheticNativeTip | "origin") =>
    appendStreamCommand({
      kind: "rollback",
      point: point === "origin" ? point : snapshotTip(point),
    });
  const holdExactQueries = (held: boolean) =>
    changeControl(async () => {
      control.exactQueriesHeld = held;
      await persistControl();
    });
  const exitNativeStream = (exitCode = 1) => {
    if (!Number.isSafeInteger(exitCode) || exitCode < 1 || exitCode > 255)
      throw new Error(
        "Synthetic native stream exit code is outside fixture bounds",
      );
    return appendStreamCommand({ kind: "exit", exitCode });
  };
  const readNativeQueries = async (): Promise<
    readonly SyntheticNativeQuery[]
  > => {
    const text = await readFile(queryLogPath, "utf8");
    return Object.freeze(
      text
        .slice(0, text.lastIndexOf("\n") + 1)
        .split("\n")
        .filter(Boolean)
        .map((line) => {
          const query = JSON.parse(line) as SyntheticNativeQuery;
          return Object.freeze({
            target: snapshotTip(query.target),
            tip: snapshotTip(query.tip),
          });
        }),
    );
  };
  let closing: Promise<void> | undefined;
  const close = () =>
    (closing ??= (async () => {
      await controlWrites;
      control.closed = true;
      const stopControl = await Promise.allSettled([persistControl()]);
      const outcomes = await Promise.allSettled(
        closed
          .splice(0)
          .reverse()
          .map((stop) => stop()),
      );
      const transports = await Promise.allSettled([
        closeSharedL1NodeTransports(),
      ]);
      const cleanup = await Promise.allSettled([
        rm(dir, { recursive: true, force: true }),
        Promise.resolve().then(() => vi.unstubAllGlobals()),
      ]);
      const errors = [
        ...stopControl,
        ...outcomes,
        ...transports,
        ...cleanup,
      ].flatMap((result) =>
        result.status === "rejected" ? [result.reason] : [],
      );
      if (errors.length > 0)
        throw new AggregateError(
          errors,
          "Synthetic origin fixture cleanup failed",
        );
    })());
  return {
    deployment,
    deploymentIdentity,
    scriptBinding,
    watcherConfig,
    l1NodeTransportBinaryPath: binaryPath,
    activationBlock,
    emptySuccessorBlock,
    activationTransactionCbor: initialization.transactionCbor,
    initializationBodyCbor: initializationTransaction.body().to_cbor_hex(),
    makeBlock,
    setNativeTip,
    appendNativeBlock,
    growNativeTip,
    rollbackNativeStream,
    holdExactQueries,
    selectCanonicalBranch,
    exitNativeStream,
    readNativeQueries,
    close,
  };
};
