import { daBlobId, splitDaBlockBytes } from "@al-ft/midgard-core/da-blob";
import {
  decodeDaBlockManifest,
  encodeDaBlockManifest,
} from "@al-ft/midgard-core/da-messages";
import { DaBlobStore } from "@al-ft/midgard-da/blob-store";
import * as SDK from "@al-ft/midgard-sdk/core";
import { Data as LucidData } from "@lucid-evolution/lucid";
import { Effect, Option } from "effect";

import * as BlockManifestsDB from "../database/block-manifests.js";
import { DatabaseError } from "../database/utils/common.js";
import { NodeConfig } from "../services/config.make-config.js";
import { ContractDeploymentIdentity } from "../services/midgard-contracts.make-midgard-contract-runtime.js";
import { daBlobStoreRoot } from "./hardening-config.js";

const fileError = (cause: unknown) =>
  new DatabaseError({
    table: BlockManifestsDB.tableName,
    message: "Failed to access the DA blob store",
    cause,
  });

export const openBlockFiles = Effect.flatMap(NodeConfig, (config) =>
  Effect.try({
    try: () => new DaBlobStore(daBlobStoreRoot(config)),
    catch: fileError,
  }),
);

/** Reassemble exactly the committed bytes. A missing or corrupt file is
 * unavailable, allowing a reader to fetch a fresh copy from the network. */
export const readManifestBytes = (manifest: Uint8Array) =>
  Effect.gen(function* () {
    const store = yield* openBlockFiles;
    const decoded = yield* Effect.option(
      Effect.try(() => decodeDaBlockManifest(manifest)),
    );
    if (Option.isNone(decoded)) return Option.none<Buffer>();
    const blobs = yield* Effect.forEach(
      decoded.value.blobs,
      ({ blobId, byteLength }) =>
        Effect.tryPromise({
          try: async () => {
            const bytes = await store.read(blobId);
            return bytes?.length === byteLength
              ? Option.some(bytes)
              : Option.none<Buffer>();
          },
          catch: fileError,
        }),
      { concurrency: 8 },
    );
    return Option.map(Option.all(blobs), (bytes) => Buffer.concat(bytes));
  });

export const readRetainedBlock = (headerHash: Uint8Array) =>
  Effect.flatMap(BlockManifestsDB.get(headerHash), (manifest) =>
    manifest === undefined
      ? Effect.succeed(Option.none<Buffer>())
      : readManifestBytes(manifest),
  );

export type RetainedBlock = Readonly<{
  headerHash: Uint8Array;
  header: Uint8Array;
  blockTime: Date;
  bytes: Uint8Array;
}>;

/** The manifest is committed after all files are durable. Readers and
 * restart recovery can reach them in pending/ until their final rename. */
const saveBlock = (
  block: RetainedBlock,
  deploymentFingerprint: Uint8Array,
  origin: BlockManifestsDB.Origin,
) =>
  Effect.gen(function* () {
    const files = yield* openBlockFiles;
    const { blobs, manifest } = yield* Effect.try({
      try: () => {
        const blobs = splitDaBlockBytes(block.bytes).map((bytes) => ({
          blobId: daBlobId(bytes),
          bytes,
        }));
        const manifest = encodeDaBlockManifest({
          header: block.header,
          deploymentFingerprint,
          blobs: blobs.map(({ blobId, bytes }) => ({
            blobId,
            byteLength: bytes.length,
          })),
        });
        return { blobs, manifest };
      },
      catch: fileError,
    });
    yield* Effect.forEach(
      blobs,
      ({ blobId, bytes }) =>
        Effect.tryPromise({
          try: () => files.writePending(blobId, bytes),
          catch: fileError,
        }),
      { concurrency: 8, discard: true },
    );
    yield* Effect.tryPromise({
      try: () => files.syncPending(),
      catch: fileError,
    });
    yield* BlockManifestsDB.put(
      block.headerHash,
      manifest,
      block.blockTime,
      origin,
    );
    yield* Effect.forEach(
      blobs,
      ({ blobId }) =>
        Effect.tryPromise({ try: () => files.move(blobId), catch: fileError }),
      { concurrency: 8, discard: true },
    );
  });

export const storeSealedBlock = (
  block: RetainedBlock & { readonly deploymentFingerprint: Uint8Array },
) => saveBlock(block, block.deploymentFingerprint, BlockManifestsDB.Origin.Own);

export const fetchedBlock = (
  headerHash: string,
  header: SDK.Header,
  blockTime: bigint,
  bytes: Buffer,
): RetainedBlock => ({
  headerHash: Buffer.from(headerHash, "hex"),
  header: Buffer.from(LucidData.to(header, SDK.Header), "hex"),
  blockTime: new Date(Number(blockTime)),
  bytes,
});

export const storeFetchedBlock = (block: RetainedBlock) =>
  Effect.gen(function* () {
    const { hubOraclePolicyId } = yield* ContractDeploymentIdentity;
    if (hubOraclePolicyId === undefined)
      return yield* fileError("missing deployment identity");
    yield* saveBlock(
      block,
      Buffer.from(hubOraclePolicyId, "hex"),
      BlockManifestsDB.Origin.Fetched,
    );
  });
