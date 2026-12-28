import { execFileSync } from "node:child_process";
import { randomBytes } from "node:crypto";
import { existsSync } from "node:fs";
import { writeFile } from "node:fs/promises";
import { join } from "node:path";

import { daBlobId, splitDaBlockBytes } from "@al-ft/midgard-core/da-blob";
import {
  buildDaCommitmentV1,
  type DaCommitmentV1Geometry,
} from "@al-ft/midgard-core/da-commitment";
import {
  identityFromSeedHex,
  loadDaLibp2pIdentity,
} from "@al-ft/midgard-core/da-libp2p-identity";
import { DA_PUBLIC_RETAINED_DA_PROTOCOLS } from "@al-ft/midgard-core/da-transport";
import {
  blockSlotFromTime,
  NAMED_NETWORK_L1_SLOT_CONFIGS,
} from "@al-ft/midgard-core/l1-slot-config";
import { DaBlobStore } from "@al-ft/midgard-da/blob-store";
import { encodeHeaderCbor } from "@al-ft/midgard-sdk/core";
import { PublicRetainedDaListener } from "da-committee-node/da/libp2p";
import { PostgresCommitteeStore } from "da-committee-node/store/postgres";
import { PostgresPublicRetainedDaStore } from "da-committee-node/store/public-retained-da";

import type { JourneyBlock } from "./fixture.js";

/** Real committee storage and the production TCP/Noise/Yamux public reader. */
export const startJourneyRetainedDa = async ({
  runDirectory,
  runEnv,
  hubOraclePolicyId,
  geometry,
}: {
  geometry: DaCommitmentV1Geometry;
  runDirectory: string;
  runEnv: Readonly<Record<string, string>>;
  hubOraclePolicyId: string;
}) => {
  const database = runEnv.MIDGARD_ISOLATED_CHAIN_POSTGRES_DATABASE!;
  const username = runEnv.MIDGARD_ISOLATED_CHAIN_POSTGRES_USER!;
  const password = runEnv.MIDGARD_ISOLATED_CHAIN_POSTGRES_PASSWORD!;
  const databaseUrl = new URL(
    `postgres://127.0.0.1:${runEnv.MIDGARD_ISOLATED_CHAIN_POSTGRES_PORT}/${database}`,
  );
  databaseUrl.username = username;
  databaseUrl.password = password;
  const writer = await PostgresCommitteeStore.open(databaseUrl.toString());
  const cleanup: (() => Promise<void>)[] = [() => writer.close()];
  const close = async () => {
    const failures: unknown[] = [];
    for (const action of cleanup.splice(0).reverse()) {
      try {
        await action();
      } catch (cause) {
        failures.push(cause);
      }
    }
    if (failures.length > 0)
      throw new AggregateError(failures, "Could not close retained DA");
  };
  try {
    const readerRole = "watcher_journey_reader";
    const readerPassword = randomBytes(32).toString("hex");
    execFileSync(
      "docker",
      [
        "exec",
        "-i",
        `${runEnv.MIDGARD_ISOLATED_CHAIN_COMPOSE_PROJECT}-postgres-1`,
        "psql",
        "-U",
        username,
        "-d",
        database,
        "-v",
        "ON_ERROR_STOP=1",
      ],
      {
        input: `DO $$ BEGIN IF NOT EXISTS (SELECT FROM pg_roles WHERE rolname = '${readerRole}') THEN CREATE ROLE ${readerRole} LOGIN; END IF; END $$;
      ALTER ROLE ${readerRole} PASSWORD '${readerPassword}';
      GRANT USAGE ON SCHEMA public TO ${readerRole};
      GRANT SELECT ON committee_blocks, committee_block_blobs TO ${readerRole};`,
        stdio: ["pipe", "pipe", "pipe"],
      },
    );
    const readerUrl = new URL(databaseUrl);
    readerUrl.username = readerRole;
    readerUrl.password = readerPassword;
    const reader = await PostgresPublicRetainedDaStore.open({
      databaseUrl: readerUrl.toString(),
      expectedRole: readerRole,
      deploymentFingerprint: hubOraclePolicyId,
    });
    cleanup.push(() => reader.close());
    const keyPath = join(runDirectory, "secrets/public-da-key.hex");
    const identity = existsSync(keyPath)
      ? await loadDaLibp2pIdentity(`file:${keyPath}`)
      : await identityFromSeedHex(randomBytes(32).toString("hex"));
    if (!existsSync(keyPath))
      await writeFile(keyPath, identity.privateKeyProtobufHex, {
        mode: 0o600,
        flag: "wx",
      });
    const blobs = new DaBlobStore(join(runDirectory, "retained-blobs"));
    const held = writer.heldBlocks(blobs);
    const listener = new PublicRetainedDaListener({
      deploymentFingerprint: hubOraclePolicyId,
      privateKey: identity.privateKey,
      store: reader,
      blobs,
      config: {
        peerId: identity.peerId,
        privateKeySource: `file:${join(runDirectory, "secrets/public-da-key.hex")}`,
        listenMultiaddrs: ["/ip4/127.0.0.1/tcp/0"],
        announceMultiaddrs: [],
        protocols: DA_PUBLIC_RETAINED_DA_PROTOCOLS,
        limits: {
          maxStreamsPerPeer: 8,
          maxInflightRequests: 32,
          maxInflightRequestsPerPeer: 8,
          requestTimeoutMs: 30_000,
        },
      },
    });
    cleanup.push(() => listener.stop());
    await listener.start();
    const [multiaddr] = listener.getMultiaddrs();
    if (multiaddr === undefined)
      throw new Error("Public DA did not bind a TCP address");
    return {
      peer: { identity: "journey-committee", multiaddr },
      retain: async (block: JourneyBlock) => {
        const parts = splitDaBlockBytes(block.payloadEnvelopeCbor);
        const refs = parts.map((blob) => ({
          blobId: daBlobId(blob),
          byteLength: blob.byteLength,
        }));
        const commitment = buildDaCommitmentV1({
          deploymentIdentity: hubOraclePolicyId,
          headerHash: block.headerHash,
          blobs: parts,
          geometry,
        });
        for (const [i, part] of parts.entries())
          await blobs.writePending(refs[i]!.blobId, part);
        // The isolated journey seeds its reader directly, without asking a member to sign.
        const result = await held.hold(
          {
            headerHash: Buffer.from(block.headerHash, "hex"),
            header: encodeHeaderCbor(block.header),
            blockSlot: blockSlotFromTime(
              NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
              block.header.endTime,
            ),
            blobs: refs,
            commitment: commitment.cbor,
          },
          { kind: "landed" },
        );
        if (result.kind !== "held" && result.kind !== "already_held")
          throw new Error(
            `Could not retain journey block ${block.headerHash}: ${result.kind}`,
          );
      },
      close,
    };
  } catch (cause) {
    await close();
    throw cause;
  }
};
