import { mkdtemp, rm } from "node:fs/promises";
import { tmpdir } from "node:os";
import { join } from "node:path";

import {
  encodeNativeMpfEventLog,
  NATIVE_MPF_OWNER_DEFAULT_CAPS,
} from "@al-ft/midgard-mpf-native";
import * as SDK from "@al-ft/midgard-sdk/core";
import { afterEach, beforeAll, describe, expect, it } from "vitest";

import { prepareEventFlatDigest } from "../src/workers/utils/mpf-event-flat-digest.js";
import {
  nativeOwnerBinaryPath,
  nativeOwnerBinaryPresent,
  nativeOwnerBinarySha256,
  warnNativeOwnerBinaryAbsent,
} from "./helpers/native-owner-binary.js";
import {
  createOwnerService,
  seedLeafLedger,
  seedOwnerLedger,
} from "./helpers/native-owner-ledger.js";

const binaryPath = nativeOwnerBinaryPath;
const binaryPresent = nativeOwnerBinaryPresent();
if (!binaryPresent) {
  warnNativeOwnerBinaryAbsent("mpf-native-owner-service.restore-concurrency");
}

describe.skipIf(!binaryPresent)(
  "production native MPF owner service lifecycle & concurrency",
  () => {
    const temporaryPaths: string[] = [];
    const binarySha256 = nativeOwnerBinarySha256();

    beforeAll(async () => {
      await prepareEventFlatDigest();
    });

    afterEach(async () => {
      await Promise.all(
        temporaryPaths
          .splice(0)
          .map((path) => rm(path, { recursive: true, force: true })),
      );
    });

    const expectRefusedReleasingLedger = async (
      levelPath: string,
      options: Parameters<typeof createOwnerService>[1],
      refusal: RegExp,
    ) => {
      await seedOwnerLedger(levelPath, SDK.EMPTY_MERKLE_TREE_ROOT);
      await expect(createOwnerService(levelPath, options)).rejects.toThrow(
        refusal,
      );
      const reopened = await createOwnerService(levelPath, {
        binaryPath,
        binarySha256,
      });
      try {
        expect((await reopened.diagnostics()).durableRoot).toBe(
          SDK.EMPTY_MERKLE_TREE_ROOT,
        );
      } finally {
        await reopened.close();
      }
    };

    it("refuses a native binary whose SHA differs from the pin and releases the ledger", async () => {
      const root = await mkdtemp(join(tmpdir(), "midgard-native-owner-sha-"));
      temporaryPaths.push(root);
      await expectRefusedReleasingLedger(
        join(root, "ledger"),
        { binaryPath, binarySha256: "00".repeat(32) },
        /binary SHA-256 mismatch/,
      );
    });

    it("enforces native frame and chunk caps and releases the ledger", async () => {
      const root = await mkdtemp(join(tmpdir(), "midgard-native-owner-caps-"));
      temporaryPaths.push(root);
      await expectRefusedReleasingLedger(
        join(root, "zero-chunk-level"),
        { binaryPath, binarySha256, maxChunkBytes: 0 },
        /maxChunkBytes must be a positive safe integer/,
      );
      await expectRefusedReleasingLedger(
        join(root, "oversized-frame-level"),
        {
          binaryPath,
          binarySha256,
          maxFrameBytes: NATIVE_MPF_OWNER_DEFAULT_CAPS.maxFrameBytes + 1,
        },
        /maxFrameBytes exceeds the compiled native owner cap/,
      );
    });

    it("serializes concurrent retain() and restoreCanonicalRoot() without self-deadlock", async () => {
      const root = await mkdtemp(
        join(tmpdir(), "midgard-native-retain-restore-"),
      );
      temporaryPaths.push(root);
      const levelPath = join(root, "ledger");
      const key1 = Buffer.alloc(32, 31);
      const key2 = Buffer.alloc(32, 32);
      const value1 = Buffer.alloc(64, 31);
      const value2 = Buffer.alloc(64, 32);
      const r0 = await seedLeafLedger(levelPath, key1, value1);

      const service = await createOwnerService(levelPath, {
        binaryPath,
        binarySha256,
      });
      try {
        const h1 = await service.fork(r0);
        const a1 = await service.applyEvents(
          h1,
          encodeNativeMpfEventLog(r0, [
            [{ type: "insert", key: key2, value: value2 }],
          ]),
        );
        await service.promote(h1);
        const r1 = a1.candidateRoot;

        // Queue retain -> restoreCanonicalRoot -> retain synchronously on the lock:
        // all three must complete without self-deadlocking.
        const firstRetain = service.retain(new Set([r0, r1]), r1);
        const restore = service.restoreCanonicalRoot({
          recoveryId: "aa".repeat(32),
          expectedRoot: r1,
          targetRoot: r0,
        });
        const secondRetain = service.retain(new Set([r0]), r0);

        const [res1, , res2] = await Promise.all([
          firstRetain,
          restore,
          secondRetain,
        ]);
        expect(res1.notRetained.size).toBe(0);
        expect(res2.notRetained.size).toBe(0);
        expect(service.currentDurableRoot()).toBe(r0);
        expect((await service.diagnostics()).durableRoot).toBe(r0);
      } finally {
        await service.close();
      }
    });
  },
);
