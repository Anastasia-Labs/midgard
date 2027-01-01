import { daBlobId } from "@al-ft/midgard-core/da-blob";
import { SqlClient } from "@effect/sql";
import { it } from "@effect/vitest";
import { Effect, Option } from "effect";
import { describe, expect } from "vitest";

import {
  openBlockFiles,
  readRetainedBlock,
  storeSealedBlock,
} from "../../src/da/retained-block.js";
import { BlockRetentionDB } from "../../src/database/index.js";
import { isolatedDb } from "./fixtures.environment.js";

export const registerAvailabilityTests = () => {
  describe("retained blocks", () => {
    it.effect("keeps a shared blob until its last reference expires", () =>
      isolatedDb(
        Effect.gen(function* () {
          const block = {
            headerHash: Buffer.alloc(28, 1),
            header: Buffer.alloc(48, 3),
            deploymentFingerprint: Buffer.alloc(28, 2),
            bytes: Buffer.from([0x41, 0x20, 0x01]),
            blockTime: new Date(1000),
          };
          const second = {
            ...block,
            headerHash: Buffer.alloc(28, 4),
            bytes: Buffer.from([1]),
          };
          yield* storeSealedBlock(block);
          yield* storeSealedBlock(block);
          yield* storeSealedBlock(second);
          expect(yield* readRetainedBlock(block.headerHash)).toEqual(
            Option.some(block.bytes),
          );
          const files = yield* openBlockFiles;
          yield* BlockRetentionDB.removeByHeaderHash(block.headerHash);
          expect(yield* readRetainedBlock(block.headerHash)).toEqual(
            Option.none(),
          );
          expect(yield* readRetainedBlock(second.headerHash)).toEqual(
            Option.some(second.bytes),
          );
          yield* BlockRetentionDB.removeByHeaderHash(second.headerHash);
          expect(
            yield* Effect.promise(() => files.read(daBlobId(second.bytes))),
          ).toBeUndefined();
        }),
      ),
    );
    it.effect(
      "refuses a conflicting sealed manifest inside a transaction",
      () =>
        isolatedDb(
          Effect.gen(function* () {
            const sql = yield* SqlClient.SqlClient;
            const block = {
              headerHash: Buffer.alloc(28, 1),
              header: Buffer.alloc(48, 3),
              deploymentFingerprint: Buffer.alloc(28, 2),
              bytes: Buffer.from([0x01]),
              blockTime: new Date(1000),
            };
            yield* storeSealedBlock(block);
            const conflict = yield* Effect.either(
              sql.withTransaction(
                storeSealedBlock({ ...block, bytes: Buffer.from([2]) }),
              ),
            );
            expect(conflict._tag).toBe("Left");
            expect(yield* readRetainedBlock(block.headerHash)).toEqual(
              Option.some(block.bytes),
            );
          }),
        ),
    );
  });
};
