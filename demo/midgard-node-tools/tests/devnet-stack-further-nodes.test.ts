import { existsSync, mkdtempSync, rmSync } from "node:fs";
import { tmpdir } from "node:os";
import { join } from "node:path";

import { SELECTED_DEPLOYMENT_PROFILE } from "@al-ft/midgard-core/deployment-profile";
import { Command } from "commander";
import { ConfigProvider, Effect } from "effect";
import { ledgerSnapshotPeersConfig } from "mg-sequencer/services/config.ledger-snapshot-peers";
import { deriveOperatorDaParams } from "mg-sequencer/transactions/initialization.derive-operator-da-params";
import { afterEach, describe, expect, it } from "vitest";

import { acceptanceDrillPlan } from "../src/devnet-stack/acceptance.js";
import { DEPLOYMENT_PROFILE } from "../src/devnet-stack/build.js";
import { drillCatalogue } from "../src/devnet-stack/chaos.js";
import {
  activeWalletRoles,
  preflightUpDaBackend,
} from "../src/devnet-stack/da-backend.js";
import { PREFLIGHT_L1_ORIGIN } from "../src/devnet-stack/deployment-origin.js";
import {
  initialFundingOutputs,
  lowBalanceReasons,
} from "../src/devnet-stack/funding.js";
import {
  FUNDING_POLICY,
  totalRoleFundingLovelace,
} from "../src/devnet-stack/funding-budget.js";
import {
  furtherNodeContext,
  furtherNodeFundingOutputs,
  furtherNodeListenEnvironment,
  furtherNodeMultiaddr,
  loadFurtherNodes,
  otherNodeMultiaddrs,
  preflightFurtherNodeConfigs,
} from "../src/devnet-stack/further-nodes.js";
import {
  type JoinNodePorts,
  joinNodeWith,
  registerJoinNode,
} from "../src/devnet-stack/further-nodes-cli.js";
import {
  loadIdentities,
  walletInfo,
  walletInfos,
} from "../src/devnet-stack/identities.js";
import { Journal } from "../src/devnet-stack/journal.js";
import { makeLayout, type RunEnv } from "../src/devnet-stack/layout.js";
import {
  nodeEnvironment,
  PREFLIGHT_ONE_SHOT,
} from "../src/devnet-stack/node-env.js";
import { serviceSpecs, supervisorPaths } from "../src/devnet-stack/services.js";

const dirs: string[] = [];
afterEach(() => {
  for (const dir of dirs.splice(0))
    rmSync(dir, { recursive: true, force: true });
});

const run: RunEnv = {
  runId: "further",
  composeProject: "further",
  networkMagic: 424242,
  ogmiosPort: 2337,
  kupoPort: 1442,
  postgresPort: 5432,
  postgresUser: "midgard",
  postgresPassword: "midgard",
  postgresDatabase: "midgard",
  cardanoImage: "cardano-node",
  postgresImage: "postgres",
  portOffset: 0,
};

/** A generated run with its identities and nothing else. */
const generatedRun = (furtherNodes?: number, committeeSize?: 2 | 7) => {
  const dir = mkdtempSync(join(tmpdir(), "devnet-stack-further-"));
  dirs.push(dir);
  const layout = makeLayout(dir);
  const identities = loadIdentities(layout, committeeSize);
  if (furtherNodes !== undefined)
    loadFurtherNodes(layout, { count: furtherNodes, runFunded: false });
  return {
    layout,
    run,
    identities,
    artifacts: {
      nativeOwnerBinary: join(layout.bin, "architecture-g-owner"),
      nativeOwnerSha256: "00".repeat(32),
      transportBinary: join(layout.bin, "midgard-l1-node-transport"),
    },
  };
};
const deployment = {
  oneShot: PREFLIGHT_ONE_SHOT,
  l1Origin: PREFLIGHT_L1_ORIGIN,
};

describe("a run's further nodes", () => {
  it("are fixed when the run is created and read back unchanged", () => {
    const { layout } = generatedRun(2);
    const nodes = loadFurtherNodes(layout);
    expect(nodes.map((node) => node.node)).toEqual([2, 3]);
    const secrets = nodes.flatMap((node) => [
      ...Object.values(node.seeds),
      node.libp2p,
    ]);
    expect(new Set(secrets).size).toBe(10);
    expect(loadFurtherNodes(layout, { count: 2, runFunded: true })).toEqual(
      nodes,
    );
    expect(() =>
      loadFurtherNodes(layout, { count: 3, runFunded: false }),
    ).toThrow("was created with 2 further node(s)");
  });

  it("cannot be added once the run's funding transaction exists", () => {
    const { layout } = generatedRun();
    expect(() =>
      loadFurtherNodes(layout, { count: 1, runFunded: true }),
    ).toThrow("was created with 0 further node(s)");
    expect(loadFurtherNodes(layout)).toEqual([]);
    expect(existsSync(join(layout.state, "further-nodes.json"))).toBe(false);
  });

  it("are paid a budget and a collateral output per wallet, inside the genesis allocation", () => {
    const { layout } = generatedRun(2);
    const outputs = furtherNodeFundingOutputs(loadFurtherNodes(layout));
    const values = outputs.filter((argument) => argument !== "--tx-out");
    // Two nodes, four wallets each, two outputs per wallet.
    expect(values).toHaveLength(16);
    expect(new Set(values.map((value) => value.split("+")[0])).size).toBe(8);
    const paid = values.reduce(
      (sum, value) => sum + BigInt(value.split("+")[1]!),
      0n,
    );
    expect(totalRoleFundingLovelace() + paid + 1_000_000_000n).toBeLessThan(
      BigInt(FUNDING_POLICY.totalSupplyLovelace) -
        BigInt(FUNDING_POLICY.delegatedSupplyLovelace),
    );
  });

  it("are refused beyond what the genesis allocation funds", () => {
    const { layout } = generatedRun();
    expect(() =>
      loadFurtherNodes(layout, { count: 1_000, runFunded: false }),
    ).toThrow("the genesis allocation funds at most");
    expect(loadFurtherNodes(layout)).toEqual([]);
  });
});

it("wires seven funded members and four scheduled operators to the same 5-of-7 committee", async () => {
  const context = generatedRun(undefined, 7);
  const { layout, identities } = context;
  new Journal(layout.journal).set("l1Origin", {
    nonceTxHash: deployment.oneShot.txHash,
    origin: deployment.l1Origin,
    recordedAt: new Date().toISOString(),
  });
  const roles = activeWalletRoles("committee-v1", 7);
  expect(() =>
    loadFurtherNodes(layout, {
      count: 9,
      runFunded: false,
      roles,
    }),
  ).toThrow("at most 8 further node(s)");
  const further = loadFurtherNodes(layout, {
    count: 3,
    runFunded: false,
    roles,
  });
  const specs = serviceSpecs(context, deployment.oneShot);
  const seats = specs.filter(({ name }) => name.startsWith("da-committee-"));
  expect(seats).toHaveLength(7);
  const drills = acceptanceDrillPlan(drillCatalogue(specs.map((s) => s.name)));
  expect(
    drills.last.filter((name) => name.startsWith("kill-da-member-")),
  ).toHaveLength(7);
  const keys = seats.map(
    ({ env }) =>
      walletInfo(env.DA_SIGNER_KEY_SOURCE!.slice("cardano-seed:".length))
        .paymentVkey,
  );
  expect(keys).toEqual([...new Set(keys)].sort());
  const command = nodeEnvironment({ ...context, role: "command" });
  const params = await Effect.runPromise(
    deriveOperatorDaParams({
      NETWORK: "Custom",
      L1_OPERATOR_SEED_PHRASE: command.L1_OPERATOR_SEED_PHRASE!,
      DA_COMMITTEE_HEX: command.DA_COMMITTEE_HEX!,
      DA_COSIGNER_SEED_PHRASE: command.DA_COSIGNER_SEED_PHRASE!,
      DA_THRESHOLD: BigInt(command.DA_THRESHOLD!),
    }),
  );
  expect(params).toMatchObject({ committee: keys.join(""), da_threshold: 5n });
  for (const field of [
    "DA_BLOB_STORE_PATH",
    "DA_COMMITTEE_DATABASE_URL",
    "DA_AVAILABILITY_SUBMITTER_KEY_SOURCE",
    "DA_LIBP2P_PRIVATE_KEY_SOURCE",
  ]) {
    expect(new Set(seats.map(({ env }) => env[field])).size).toBe(7);
  }
  const outputs = initialFundingOutputs(
    walletInfos(identities),
    "1 asset",
    roles,
  );
  for (const { env } of seats) {
    const address = walletInfo(
      env.DA_AVAILABILITY_SUBMITTER_KEY_SOURCE!.slice("seed:".length),
    ).address;
    expect(outputs.filter((v) => v.startsWith(address + "+"))).toHaveLength(2);
  }
  const replica = specs.find((s) => s.name === "mg-node")!;
  const operators = [
    specs.find((s) => s.name === "node")!.env,
    ...further.map((f) => furtherNodeListenEnvironment(context, f, deployment)),
  ];
  expect(operators).toHaveLength(4);
  for (const env of operators) {
    expect(env).toMatchObject({
      DA_COMMITTEE_HEX: keys.join(""),
      DA_THRESHOLD: "5",
    });
    expect(env.DA_COSIGNER_SEED_PHRASE).toBeUndefined();
    expect(env.L2_TX_PEERS!.split(",")).toHaveLength(3);
    expect(replica.args).toContain(
      walletInfo(env.L1_OPERATOR_SEED_PHRASE!).paymentKeyHash +
        "=" +
        env.MIDGARD_NODE_URL,
    );
  }
  expect(loadIdentities(layout)).toEqual(identities);
  expect(() => preflightUpDaBackend(layout, undefined, 2)).toThrow(
    "fixed at 7",
  );
  expect(lowBalanceReasons({ daAvailability6: 0n })).toHaveLength(1);
});

describe("a further node's environment", () => {
  it("is another operator's node on the same deployment", async () => {
    const context = generatedRun(2);
    const [second, third] = loadFurtherNodes(context.layout);
    const stack = nodeEnvironment({
      ...context,
      ...deployment,
      role: "listen",
    });
    const env = furtherNodeListenEnvironment(context, second!, deployment);
    // Its own keys, database, store, ports and producer manifest.
    for (const own of [
      "L1_OPERATOR_SEED_PHRASE",
      "L1_OPERATOR_SEED_PHRASE_FOR_MERGE_TX",
      "L1_SETTLEMENT_SEED_PHRASE",
      "L1_REFERENCE_SCRIPT_SEED_PHRASE",
      "DA_LIBP2P_PRIVATE_KEY_SOURCE",
      "POSTGRES_DB",
      "LEDGER_MPF_DB_PATH",
      "DA_BLOB_STORE_PATH",
      "PORT",
      "MIDGARD_NODE_URL",
      "PROM_METRICS_PORT",
      "MIDGARD_DEPLOYMENT_MANIFEST_PATH",
    ])
      expect(env[own], own).not.toBe(stack[own]);
    expect(env.L1_OPERATOR_SEED_PHRASE).toBe(second!.seeds.operator);
    expect(env.POSTGRES_DB).toBe("midgard_node_2");
    // The deployment's reference scripts are at the stack node's wallet; the
    // node refuses a deployment manifest that names another address.
    const published = walletInfo(
      stack.L1_REFERENCE_SCRIPT_SEED_PHRASE!,
    ).address;
    expect(stack.L1_REFERENCE_SCRIPT_DEPLOY_ADDRESS).toBeUndefined();
    expect(env.L1_REFERENCE_SCRIPT_DEPLOY_ADDRESS).toBe(published);
    expect(
      nodeEnvironment({
        ...furtherNodeContext(context, second!),
        ...deployment,
        role: "command",
      }).L1_REFERENCE_SCRIPT_DEPLOY_ADDRESS,
    ).toBe(published);
    // The committee's second key stays with the stack's node.
    expect(stack.DA_COSIGNER_SEED_PHRASE).toBeDefined();
    expect(env.DA_COSIGNER_SEED_PHRASE).toBeUndefined();
    // The deployment is the stack's.
    for (const shared of [
      "MIDGARD_DEPLOYMENT_PROFILE",
      "HUB_ORACLE_ONE_SHOT_TX_HASH",
      "L1_ORIGIN",
      "L1_NODE_SOCKET_PATH",
      "DA_THRESHOLD",
    ])
      expect(env[shared], shared).toBe(stack[shared]);
    // A node without a ledger asks the stack's node, then the other node.
    const peers = env.LEDGER_SNAPSHOT_PEERS!.split(",");
    expect(peers).toHaveLength(2);
    expect(peers[0]).toMatch(/^\/ip4\/127\.0\.0\.1\/tcp\/39002\/p2p\//);
    expect(peers[1]).toBe(furtherNodeMultiaddr(run, third!));
    const parsed = await Effect.runPromise(
      ledgerSnapshotPeersConfig.pipe(
        Effect.withConfigProvider(
          ConfigProvider.fromMap(new Map(Object.entries(env))),
        ),
      ),
    );
    expect(parsed.map((peer) => peer.multiaddr)).toEqual(peers);
    expect(env.L2_TX_PEERS).toBe(peers.join(","));
  });

  it("gives every node of the run the others as transaction peers", () => {
    const context = generatedRun(2);
    const [second, third] = loadFurtherNodes(context.layout);
    const node1Addr = otherNodeMultiaddrs(context, 2)[0]!;
    expect(node1Addr).toMatch(/^\/ip4\/127\.0\.0\.1\/tcp\/39002\/p2p\//);
    expect(otherNodeMultiaddrs(context, 1)).toEqual([
      furtherNodeMultiaddr(run, second!),
      furtherNodeMultiaddr(run, third!),
    ]);
    expect(otherNodeMultiaddrs(context, 3)).toEqual([
      node1Addr,
      furtherNodeMultiaddr(run, second!),
    ]);
    expect(otherNodeMultiaddrs(generatedRun(), 1)).toEqual([]);
  });

  it("keeps its supervisor's records apart from the stack's", () => {
    const context = generatedRun(1);
    const own = furtherNodeContext(
      context,
      loadFurtherNodes(context.layout)[0]!,
    );
    const stack = supervisorPaths(context);
    const further = supervisorPaths(own);
    // The stack's supervisor stops every service it finds in its own records.
    expect(further.pidDir).not.toBe(stack.pidDir);
    expect(further.events).not.toBe(stack.events);
    expect(own.layout.supervisorPid).not.toBe(context.layout.supervisorPid);
    expect(further.runDir).toBe(stack.runDir);
  });

  it("is not started by join-node --no-wait unless registration is skipped too", async () => {
    let touchedRun = false;
    const program = new Command().exitOverride();
    registerJoinNode(
      program,
      () => generatedRun(1).layout,
      () => {
        touchedRun = true;
        throw new Error("the run was read");
      },
    );
    await expect(
      program.parseAsync(
        ["join-node", "--run-dir", "/run", "--node", "2", "--no-wait"],
        { from: "user" },
      ),
    ).rejects.toThrow("--no-wait registers nothing; pass --no-register");
    expect(touchedRun).toBe(false);
  });

  const recordingPorts = () => {
    const calls: string[] = [];
    const ports: JoinNodePorts = {
      name: "node-2",
      stop: () => Promise.resolve(void calls.push("stop")),
      start: () => Promise.resolve(calls.push("start")),
      waitReady: () => Promise.resolve(void calls.push("ready")),
      register: (l1) => Promise.resolve(void calls.push(`register:${l1}`)),
    };
    return { calls, ports };
  };

  it("registers its operator through the node once join-node has it ready", async () => {
    const { calls, ports } = recordingPorts();
    await joinNodeWith(ports, { register: true, wait: true, rejoin: false });
    expect(calls).toEqual(["start", "ready", "register:node"]);
  });

  it("registers a removed operator again with the node stopped, then starts it, under join-node --rejoin", async () => {
    const { calls, ports } = recordingPorts();
    await joinNodeWith(ports, { register: true, wait: true, rejoin: true });
    // A node whose operator is removed exits as soon as it starts.
    expect(calls).toEqual(["stop", "register:kupmios", "start", "ready"]);
  });

  it("is not rejoined without registering and waiting", async () => {
    const { calls, ports } = recordingPorts();
    await expect(
      joinNodeWith(ports, { register: false, wait: true, rejoin: true }),
    ).rejects.toThrow("--rejoin registers and waits");
    expect(calls).toEqual([]);
  });

  // Widened: the compiled profile's literal type depends on the build.
  const compiledProfile: string = SELECTED_DEPLOYMENT_PROFILE.name;
  it.skipIf(compiledProfile !== DEPLOYMENT_PROFILE)(
    `is accepted by the node's configuration parser (needs ${DEPLOYMENT_PROFILE} compiled)`,
    async () => {
      await preflightFurtherNodeConfigs(generatedRun(2));
    },
  );
});
