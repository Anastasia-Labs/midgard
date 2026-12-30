import {
  encodeCborArrayRaw,
  encodeCborBytes,
  encodeCborMapRaw,
  encodeCborUnsigned,
} from "@al-ft/midgard-core/codec/cbor";
import { computeHash32 } from "@al-ft/midgard-core/codec/hash";
import { decodeBlock } from "@al-ft/midgard-l1-follower";
import { CML } from "@lucid-evolution/lucid";

import { type WatcherUserEventScriptBinding } from "../../src/runtime/deployment-identity.verify-watcher-user-event-script-binding.js";
import type { LedgerProtocolParameterOverrides } from "./ledger-protocol-parameters.js";
import {
  type MadeOriginDeployment,
  makeConfig,
  type Point,
  pointAt,
  type SyntheticUserEventBlock,
} from "./user-event-origin-fixture.make-config.js";

const EMPTY_BODY_PARTS = [
  encodeCborArrayRaw([]),
  encodeCborArrayRaw([]),
  encodeCborMapRaw([]),
  encodeCborArrayRaw([]),
] as const;

const EMPTY_STRING_ARRAY = Object.freeze([] as readonly string[]);

let cachedEmptyHeaderTail: Buffer | undefined;

const emptyHeaderPrefix = (
  blockNo: bigint,
  slot: bigint,
  parentBlockHash: string,
): Buffer =>
  Buffer.concat([
    Buffer.from([0x82, 0x8a]),
    encodeCborUnsigned(blockNo),
    encodeCborUnsigned(slot),
    Buffer.from([0x58, 0x20]),
    Buffer.from(parentBlockHash, "hex"),
  ]);

const buildEmptyBlockFast = (
  parentPoint: Point,
  slotInterval: bigint,
  headerTail: Buffer,
): SyntheticUserEventBlock => {
  const blockNo = BigInt(parentPoint.blockNo) + 1n;
  const slot = BigInt(parentPoint.slot) + slotInterval;
  const headerBytes = Buffer.concat([
    emptyHeaderPrefix(blockNo, slot, parentPoint.blockHash),
    headerTail,
  ]);
  const point = pointAt(
    computeHash32(headerBytes).toString("hex"),
    blockNo,
    slot,
  );
  const rawBlock = encodeCborArrayRaw([headerBytes, ...EMPTY_BODY_PARTS]);
  const nativeBlock = Object.freeze({
    rawBlockCbor: rawBlock.toString("hex"),
    transactionIds: EMPTY_STRING_ARRAY,
    transactionCbors: EMPTY_STRING_ARRAY,
  });
  return Object.freeze({ point, parentPoint, nativeBlock });
};

export type SyntheticSlotConfig = Readonly<{
  readonly zeroTime: number;
  readonly zeroSlot: number;
  readonly slotLength: number;
}>;

/**
 * Encodes `system_start` and `era_history` Conway LSQ answers matching a
 * linear `slotConfig` so the synthetic fake node answers the follower's
 * `l1_node_behind` check cleanly instead of refusing with `unknown_query`.
 */
export const encodeSlotConfigLedgerAnswers = (
  slotConfig: SyntheticSlotConfig,
): Readonly<{
  readonly systemStartHex: string;
  readonly eraHistoryHex: string;
}> => {
  const date = new Date(slotConfig.zeroTime);
  const year = date.getUTCFullYear();
  const deltaMs = slotConfig.zeroTime - Date.UTC(year, 0, 1);
  const dayOfYear = Math.floor(deltaMs / 86_400_000) + 1;
  const picosecondsOfDay = BigInt(deltaMs % 86_400_000) * 1_000_000_000n;
  const systemStart = encodeCborArrayRaw([
    encodeCborUnsigned(BigInt(year)),
    encodeCborUnsigned(BigInt(dayOfYear)),
    encodeCborUnsigned(picosecondsOfDay),
  ]);
  const era = encodeCborArrayRaw([
    encodeCborArrayRaw([
      encodeCborUnsigned(0n),
      encodeCborUnsigned(BigInt(slotConfig.zeroSlot)),
      encodeCborUnsigned(0n),
    ]),
    Buffer.from([0xf6]),
    encodeCborArrayRaw([
      encodeCborUnsigned(432_000n),
      encodeCborUnsigned(BigInt(slotConfig.slotLength)),
    ]),
  ]);
  const eraHistory = encodeCborArrayRaw([era]);
  return {
    systemStartHex: systemStart.toString("hex"),
    eraHistoryHex: eraHistory.toString("hex"),
  };
};

export const buildBlock = (
  transactions: readonly string[],
  parentPoint: Point,
  slotInterval = 1n,
): SyntheticUserEventBlock => {
  if (transactions.length === 0 && cachedEmptyHeaderTail !== undefined) {
    return buildEmptyBlockFast(
      parentPoint,
      slotInterval,
      cachedEmptyHeaderTail,
    );
  }
  const frames = transactions.map((cbor) =>
    CML.Transaction.from_cbor_hex(cbor),
  );
  const bodyParts = [
    encodeCborArrayRaw(frames.map((tx) => tx.body().to_cbor_bytes())),
    encodeCborArrayRaw(frames.map((tx) => tx.witness_set().to_cbor_bytes())),
    encodeCborMapRaw(
      frames.flatMap((tx, index) => {
        const auxiliary = tx.auxiliary_data();
        return auxiliary === undefined
          ? []
          : [
              [
                encodeCborUnsigned(BigInt(index)),
                auxiliary.to_cbor_bytes(),
              ] as const,
            ];
      }),
    ),
    encodeCborArrayRaw(
      frames.flatMap((tx, index) =>
        tx.is_valid() ? [] : [encodeCborUnsigned(BigInt(index))],
      ),
    ),
  ];
  const bodyHash = computeHash32(
    Buffer.concat(bodyParts.map((part) => computeHash32(part))),
  );
  const headerBody = CML.HeaderBody.new(
    BigInt(parentPoint.blockNo) + 1n,
    BigInt(parentPoint.slot) + slotInterval,
    CML.BlockHeaderHash.from_hex(parentPoint.blockHash),
    CML.PublicKey.from_bytes(new Uint8Array(32).fill(1)),
    CML.VRFVkey.from_raw_bytes(new Uint8Array(32).fill(2)),
    CML.VRFCert.new(new Uint8Array(64).fill(3), new Uint8Array(80).fill(4)),
    BigInt(bodyParts.reduce((size, part) => size + part.length, 0)),
    CML.BlockBodyHash.from_raw_bytes(bodyHash),
    CML.OperationalCert.new(
      CML.KESVkey.from_raw_bytes(new Uint8Array(32).fill(5)),
      0n,
      0n,
      CML.Ed25519Signature.from_raw_bytes(new Uint8Array(64).fill(6)),
    ),
    CML.ProtocolVersion.new(9n, 0n),
  );
  const header = CML.Header.new(
    headerBody,
    CML.KESSignature.from_cbor_bytes(
      encodeCborBytes(new Uint8Array(448).fill(7)),
    ),
  );
  const headerBytes = header.to_cbor_bytes();
  if (transactions.length === 0 && cachedEmptyHeaderTail === undefined) {
    const prefix = emptyHeaderPrefix(
      headerBody.block_number(),
      headerBody.slot(),
      parentPoint.blockHash,
    );
    const headerBuf = Buffer.from(headerBytes);
    if (!headerBuf.subarray(0, prefix.length).equals(prefix)) {
      throw new Error("Unexpected CML header prefix for synthetic empty block");
    }
    cachedEmptyHeaderTail = Buffer.from(headerBuf.subarray(prefix.length));
  }
  const point = pointAt(
    computeHash32(headerBytes).toString("hex"),
    headerBody.block_number(),
    headerBody.slot(),
  );
  const rawBlock = encodeCborArrayRaw([headerBytes, ...bodyParts]);
  // The follower's decoder reads the block the watcher would follow: it must
  // name this header and these transactions, in this order.
  const decoded = decodeBlock(rawBlock);
  const transactionIds = decoded.txs.map((tx) => tx.hash.toString("hex"));
  if (
    decoded.point.hash.toString("hex") !== point.blockHash ||
    transactionIds.length !== frames.length ||
    frames.some(
      (tx, index) =>
        CML.hash_transaction(tx.body()).to_hex() !== transactionIds[index],
    )
  )
    throw new Error("Synthetic block changed a transaction identity");
  const nativeBlock = Object.freeze({
    rawBlockCbor: rawBlock.toString("hex"),
    transactionIds: Object.freeze(transactionIds),
    // Each frame as the block carries it: its body, witnesses, validity and
    // auxiliary data, reassembled.
    transactionCbors: Object.freeze(
      frames.map((tx) =>
        CML.Transaction.new(
          tx.body(),
          tx.witness_set(),
          tx.is_valid(),
          tx.auxiliary_data(),
        ).to_cbor_hex(),
      ),
    ),
  });
  return Object.freeze({ point, parentPoint, nativeBlock });
};

export type SyntheticNativeTip = Readonly<{
  blockHash: string;
  blockNo: string;
  slot: string;
}>;

export type SyntheticNativeQuery = Readonly<{
  target: SyntheticNativeTip;
  tip: SyntheticNativeTip;
}>;

export type OriginDeployment = Omit<
  MadeOriginDeployment,
  "signedIdentity" | "trustRoots"
> & {
  signedIdentity: unknown;
  trustRoots: readonly MadeOriginDeployment["trustRoots"][number][];
};

export type SyntheticUserEventOriginFixtureOptions = Readonly<{
  nativeTipBaseDepth?: number;
  nativeTipMode?: "query_counter" | "controlled";
  blockSlotInterval?: number;
  ruleBundleCommitment?: string;
  nodeProtocolParameters?: LedgerProtocolParameterOverrides;
  slotConfig?: SyntheticSlotConfig;
  published?: Readonly<{
    deployment: OriginDeployment;
    transactionCbor: string;
    inclusionSlot?: number;
    creatingTransactions: readonly Readonly<{ transactionCbor: string }>[];
  }>;
}>;

export type SyntheticUserEventOriginFixture = Readonly<{
  deployment: OriginDeployment;
  deploymentIdentity: MadeOriginDeployment["result"];
  scriptBinding: WatcherUserEventScriptBinding;
  watcherConfig: ReturnType<typeof makeConfig>;
  l1NodeTransportBinaryPath: string;
  activationBlock: SyntheticUserEventBlock;
  emptySuccessorBlock: SyntheticUserEventBlock;
  activationTransactionCbor: string;
  initializationBodyCbor: string;
  makeBlock: (
    input: Readonly<{
      transactions: readonly string[];
      creatingBodies?: readonly string[];
      parent?: SyntheticUserEventBlock;
      slot?: number;
    }>,
  ) => Promise<SyntheticUserEventBlock>;
  /** Controlled mode only. Set the initial tip before starting a monitor. */
  setNativeTip: (tip: SyntheticNativeTip) => Promise<void>;
  /** Append to the current controlled tip and publish the new tip atomically. */
  appendNativeBlock: (
    input: Readonly<{ transactions: readonly string[]; slot: number }>,
  ) => Promise<SyntheticUserEventBlock>;
  /** Adds actual empty native frames descending from the current controlled tip. */
  growNativeTip: (
    count?: number,
    minimumFirstSlot?: number,
  ) => Promise<SyntheticNativeTip>;
  rollbackNativeStream: (point: SyntheticNativeTip | "origin") => Promise<void>;
  /**
   * Hold new exact-point sessions before readiness until released, so a test
   * can observe the state a native recovery passes through while it waits.
   */
  holdExactQueries: (held: boolean) => Promise<void>;
  /** Select a registered branch; orphan exact-point queries and intersections fail. */
  selectCanonicalBranch: (tip: SyntheticNativeTip) => Promise<void>;
  exitNativeStream: (exitCode?: number) => Promise<void>;
  /** Descriptive acquisitions recorded by the actual helper subprocess. */
  readNativeQueries: () => Promise<readonly SyntheticNativeQuery[]>;
  close: () => Promise<void>;
}>;
