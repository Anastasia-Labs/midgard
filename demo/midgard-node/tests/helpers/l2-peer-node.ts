/**
 * A Midgard node for L2 transaction sharing tests: the production `/submit`
 * handler over HTTP behind the production HTTP ingress, and the production
 * libp2p L2 peer handlers (`l2-peer/txs/v1`, `l2-peer/inventory/v1`) over a
 * real local libp2p TCP+Noise+Yamux host, on its own Postgres database, with
 * the production tx-queue processor (inline Phase A) drained on demand and,
 * when it has peers, the production forwarder fiber running.
 */
import { once } from "node:events";
import { createServer } from "node:http";
import type { AddressInfo } from "node:net";

import { MIDGARD_CONSENSUS_PROFILE } from "@al-ft/midgard-core/consensus-profile";
import { HttpRouter } from "@effect/platform";
import { NodeHttpServer } from "@effect/platform-node";
import { SqlClient } from "@effect/sql";
import { generateKeyPair } from "@libp2p/crypto/keys";
import type { LucidEvolution } from "@lucid-evolution/lucid";
import { Effect, Fiber, Layer, ManagedRuntime, Ref } from "effect";

import { submissionCheckConfig } from "../../src/commands/http/submission-check.js";
import {
  isSubmitRequest,
  makeSubmitRequestHandler,
} from "../../src/commands/http/submit.js";
import { submittedTxRules } from "../../src/commands/http/transaction-admission.js";
import {
  createHttpIngress,
  withHttpIngress,
} from "../../src/commands/listen-http-ingress.js";
import { MempoolLedgerDB } from "../../src/database/index.js";
import { l2TxPeerForwarderFiber } from "../../src/fibers/l2-tx-peer-forwarder.js";
import { txQueueProcessorDrainOnce } from "../../src/fibers/tx-queue-processor.tx-queue-processor-drain-once.js";
import {
  createL2PeerStreamHandlers,
  handleL2PeerInventoryFrame,
  handleL2PeerTxsFrame,
} from "../../src/l2-peer/libp2p-handlers.js";
import {
  type StandaloneL2PeerLibp2pServer,
  startStandaloneL2PeerLibp2pServer,
} from "../../src/l2-peer/libp2p-transport.js";
import {
  l2PeerInventoryProtocolId,
  l2PeerTxsProtocolId,
} from "../../src/l2-peer/protocol.js";
import {
  AdmissionWriter,
  AdmissionWriterLive,
} from "../../src/services/admission-writer.js";
import { Database } from "../../src/services/database.js";
import type { HttpRateLimitPolicy } from "../../src/services/http-rate-limits.js";
import {
  ContractDeploymentIdentity,
  Globals,
  Lucid,
  markMempoolLedgerStale,
  MidgardContracts,
  NodeConfig,
  type NodeConfigDep,
  rebuildAdmissionInputClaimsOnStartup,
  ValidationPool,
  type ValidationPoolService,
} from "../../src/services/index.js";
import { mempoolLedgerCacheLayer } from "../../src/services/mempool-ledger-cache.js";
import { createSubmitCheckPool } from "../../src/services/submit-check-pool.js";
import { WriteBehindLive } from "../../src/services/write-behind.js";
import { provideDatabaseLayers, resetApplicationTables } from "../utils.js";
import { testDriverRecompute, testWrite } from "./driver-recompute.js";
import {
  buildTransfer,
  type L2Output,
  PEER_TEST_DEPLOYMENT,
  submitTx,
  type TestOperator,
} from "./l2-peer-client.js";
import { withPostgresDb } from "./l2-peer-database.js";
import { fetchLocalUtxos } from "./local-l2-transfer.js";

export {
  buildTransfer,
  type L2Output,
  l2Output,
  operatorFromSeed,
  PEER_TEST_DEPLOYMENT,
  PEER_TEST_INVENTORY_PROTOCOL,
  PEER_TEST_TXS_PROTOCOL,
  peerRawRequest,
  post,
  type PostReply,
  signedPeerRequest,
  submitTx,
  type TestOperator,
} from "./l2-peer-client.js";

const inlineValidationPool = {
  poolSize: 0,
  consensusProfile: MIDGARD_CONSENSUS_PROFILE,
  ready: Effect.void,
  runPhaseAChunk: () => Effect.die("the inline path never reaches a worker"),
} as unknown as ValidationPoolService;

type Libp2pPrivateKey = Awaited<ReturnType<typeof generateKeyPair>>;

export type PeerNodeOptions = {
  readonly database?: string;
  readonly operator: TestOperator;
  readonly activeOperators: readonly string[];
  readonly peers?: readonly string[];
  readonly lucid: LucidEvolution;
  readonly l1?: Record<string, unknown>;
  readonly contracts?: unknown;
  readonly config?: Partial<NodeConfigDep>;
  readonly port?: number;
  readonly p2pPort?: number;
  readonly p2pPrivateKey?: Libp2pPrivateKey;
  readonly ingressPolicy?: HttpRateLimitPolicy;
  readonly checkWorker?: URL;
};

const ADMISSION_SETTLE_MS = 30_000;

const tcpPortFromMultiaddr = (ma: string): number => {
  const match = /\/tcp\/([0-9]+)\//u.exec(ma);
  if (match === null) throw new Error(`Missing /tcp/<port> in ${ma}`);
  return Number(match[1]);
};

export const startPeerNode = async (options: PeerNodeOptions) => {
  const database = options.database ?? process.env.POSTGRES_DB ?? "";
  const configLayer = Layer.effect(
    NodeConfig,
    Effect.map(NodeConfig, (config) => ({
      ...config,
      POSTGRES_DB: database,
      L1_OPERATOR_SEED_PHRASE: options.operator.seedPhrase,
      L2_TX_PEERS: options.peers ?? [],
      ...options.config,
    })),
  ).pipe(Layer.provide(NodeConfig.layer));
  const base = Layer.mergeAll(configLayer, Database.layer, Globals.Default);
  const layer = Layer.mergeAll(
    WriteBehindLive,
    AdmissionWriterLive,
    mempoolLedgerCacheLayer,
    Layer.succeed(ValidationPool, inlineValidationPool),
    Layer.succeed(Lucid, {
      api: options.lucid,
      ...options.l1,
    } as unknown as Lucid),
    Layer.succeed(
      MidgardContracts,
      (options.contracts ?? {
        hubOracle: { policyId: PEER_TEST_DEPLOYMENT },
      }) as MidgardContracts,
    ),
    Layer.succeed(
      ContractDeploymentIdentity,
      ContractDeploymentIdentity.make({
        kind: "derived",
        consensusProfile: MIDGARD_CONSENSUS_PROFILE,
      }),
    ),
  ).pipe(Layer.provideMerge(base));
  const runtime = await withPostgresDb(database, async () => {
    const built = ManagedRuntime.make(layer);
    await built.runtime();
    return built;
  });
  const run = <A, E>(
    effect: Effect.Effect<
      A,
      E,
      ManagedRuntime.ManagedRuntime.Context<typeof runtime>
    >,
  ) => runtime.runPromise(effect);
  const globals = await run(Globals);
  const config = await run(NodeConfig);
  const deployment = (await run(MidgardContracts)).hubOracle.policyId;
  const txsProtocolId = l2PeerTxsProtocolId(deployment);
  const inventoryProtocolId = l2PeerInventoryProtocolId(deployment);

  await run(
    Ref.set(globals.OPERATOR_SET, {
      set: {
        active: options.activeOperators.map((key) => ({
          datum: { key: { Key: { key } } },
        })),
      },
    } as never),
  );
  await run(
    Effect.flatMap(testDriverRecompute(), (driver) =>
      driver.run("peer node start"),
    ),
  );
  await run(rebuildAdmissionInputClaimsOnStartup());

  const checkPool = createSubmitCheckPool({
    size: 1,
    maxQueued: config.SUBMIT_INGRESS_WORKER_QUEUE,
    maxQueuedBytes: config.SUBMIT_INGRESS_MAX_IN_FLIGHT_BYTES,
    config: submissionCheckConfig(config, await run(submittedTxRules)),
    ...(options.checkWorker && { entry: options.checkWorker }),
  });
  if (options.checkWorker === undefined && !(await checkPool.whenReady(30_000)))
    throw new Error("the submit check worker did not load");

  const received = new Map<string, number>();
  const bump = (key: string) => received.set(key, (received.get(key) ?? 0) + 1);

  const ingress = createHttpIngress(
    options.ingressPolicy === undefined
      ? {}
      : { policy: options.ingressPolicy },
  );
  const emptyRouter = await run(
    NodeHttpServer.makeHandler(
      withHttpIngress(HttpRouter.empty, ingress) as unknown as Effect.Effect<
        never,
        never,
        never
      >,
    ),
  );
  const submitHandler = await run(
    makeSubmitRequestHandler({
      wakeTxQueueProcessor: Effect.void,
      checkPool,
      ingress,
    }),
  );
  const server = createServer((request, response) => {
    const path = (request.url ?? "").split("?", 1)[0]!;
    bump(path);
    if (isSubmitRequest(request)) submitHandler(request, response);
    else emptyRouter(request, response);
  });
  server.listen(options.port ?? 0, "127.0.0.1");
  await once(server, "listening");
  const port = (server.address() as AddressInfo).port;
  const url = `http://127.0.0.1:${port.toString()}`;

  const p2pPrivateKey =
    options.p2pPrivateKey ?? (await generateKeyPair("Ed25519"));
  const handlers = createL2PeerStreamHandlers({
    deploymentPolicyIdHex: deployment,
    handleTxsFrame: async (rawFrame) => {
      bump(txsProtocolId);
      return run(handleL2PeerTxsFrame(rawFrame, Effect.void, checkPool));
    },
    handleInventoryFrame: async (rawFrame) => {
      bump(inventoryProtocolId);
      return run(handleL2PeerInventoryFrame(rawFrame));
    },
  });
  let p2pServer: StandaloneL2PeerLibp2pServer | undefined =
    await startStandaloneL2PeerLibp2pServer({
      listenMultiaddrs: [
        `/ip4/127.0.0.1/tcp/${(options.p2pPort ?? 0).toString()}`,
      ],
      handlers,
      privateKey: p2pPrivateKey,
    });
  const peerMultiaddr = p2pServer.multiaddr;
  const p2pPort = tcpPortFromMultiaddr(peerMultiaddr);

  const forwarder =
    (options.peers ?? []).length > 0
      ? runtime.runFork(l2TxPeerForwarderFiber)
      : undefined;

  const admissions = () =>
    run(
      Effect.gen(function* () {
        yield* (yield* AdmissionWriter).flush;
        const sql = yield* SqlClient.SqlClient;
        return yield* sql<{
          tx_id: Buffer;
          status: string;
          submit_source: string;
          reject_code: string | null;
        }>`SELECT tx_id, status, submit_source, reject_code
          FROM tx_admissions ORDER BY arrival_seq`;
      }),
    );
  const mempool = () =>
    run(
      Effect.gen(function* () {
        const sql = yield* SqlClient.SqlClient;
        return yield* sql<{ tx_id: Buffer; tx: Buffer }>`
          SELECT tx_id, tx FROM mempool ORDER BY tx_id`;
      }),
    );

  let closed = false;

  const drain = async () => {
    const deadline = performance.now() + ADMISSION_SETTLE_MS;
    for (;;) {
      await run(Effect.flatMap(AdmissionWriter, (writer) => writer.flush));
      await run(txQueueProcessorDrainOnce());
      const open = (await admissions()).filter(
        ({ status }) => status === "queued" || status === "validating",
      );
      if (open.length === 0) return;
      if (performance.now() >= deadline)
        throw new Error(
          `Admission left ${open.length.toString()} rows open after draining`,
        );
      await new Promise((resolve) => setTimeout(resolve, 20));
    }
  };

  return {
    url,
    port,
    peerMultiaddr,
    p2pPort,
    p2pPrivateKey,
    txsProtocolId,
    inventoryProtocolId,
    config,
    globals,
    operator: options.operator,
    run,
    drain,
    admissions,
    mempool,
    received: (key: string) => received.get(key) ?? 0,
    seedLedger: (outputs: readonly L2Output[]) =>
      run(
        testWrite(
          MempoolLedgerDB.insert(
            outputs.map((output) => ({
              tx_id: Buffer.from(output.txHash, "hex"),
              outref: output.outrefCbor,
              output: output.outputCbor,
              address: output.address,
              source_event_id: null,
            })),
          ),
        ).pipe(
          Effect.zipRight(
            markMempoolLedgerStale(
              globals,
              outputs.map((output) => output.outrefCbor.toString("hex")),
            ),
          ),
        ),
      ),
    spendable: (address: string) => run(fetchLocalUtxos(address)),
    stopServing: async () => {
      if (p2pServer !== undefined) {
        const current = p2pServer;
        p2pServer = undefined;
        await current.close();
      }
      if (server.listening) {
        server.closeAllConnections();
        await new Promise<void>((resolve, reject) =>
          server.close((error) => (error ? reject(error) : resolve())),
        );
      }
    },
    resumeServing: async () => {
      if (!server.listening) {
        server.listen(port, "127.0.0.1");
        await once(server, "listening");
      }
      if (p2pServer === undefined) {
        p2pServer = await startStandaloneL2PeerLibp2pServer({
          listenMultiaddrs: [`/ip4/127.0.0.1/tcp/${p2pPort.toString()}`],
          handlers,
          privateKey: p2pPrivateKey,
        });
      }
    },
    close: async () => {
      if (closed) return;
      closed = true;
      if (forwarder !== undefined)
        await runtime.runPromise(Fiber.interrupt(forwarder));
      if (p2pServer !== undefined) {
        const current = p2pServer;
        p2pServer = undefined;
        await current.close();
      }
      if (server.listening) {
        server.closeAllConnections();
        await new Promise<void>((resolve) => server.close(() => resolve()));
      }
      await checkPool.close();
      await runtime.dispose();
    },
  };
};
export type PeerNode = Awaited<ReturnType<typeof startPeerNode>>;

export const startShardNode = async (options: PeerNodeOptions) => {
  await Effect.runPromise(provideDatabaseLayers(resetApplicationTables));
  return startPeerNode(options);
};

export const buildChain = async (
  start: () => Promise<PeerNode>,
  user: TestOperator,
  funding: L2Output,
) => {
  const node = await start();
  try {
    const parent = await buildTransfer(
      user,
      [funding],
      10_000_000n,
      node.config,
    );
    if ((await submitTx(node.url, parent.txCbor)).status !== 202)
      throw new Error("The scratch node did not admit the parent");
    await node.drain();
    const outputs = (await node.spendable(user.address)).filter(
      (utxo) => utxo.txHash === parent.txIdHex,
    );
    const child = await buildTransfer(user, outputs, 5_000_000n, node.config);
    return { parent, child };
  } finally {
    await node.close();
  }
};
