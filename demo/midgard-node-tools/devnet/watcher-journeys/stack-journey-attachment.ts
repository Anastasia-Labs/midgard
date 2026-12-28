import { createHash } from "node:crypto";
import { mkdir, readFile } from "node:fs/promises";

import {
  DEPLOYMENT_MANIFEST_REFERENCE_SCRIPT_CONTRACT_BY_ROLE,
  type DeploymentManifest,
  verifyFinalizedDeploymentManifest,
} from "@al-ft/midgard-core/deployment-manifest-identity";
import {
  type AllowList,
  requireAllowListed,
} from "@al-ft/midgard-core/deployment-profile";
import {
  nativeLedgerAuthoritySource,
  readNativeLedgerGenesis,
} from "@al-ft/midgard-l1-follower/native-reward-account";
import { readProtocolParams } from "@al-ft/midgard-sdk/core";
import {
  type OutRef,
  paymentCredentialOf,
  SLOT_CONFIG_NETWORK,
  type UTxO,
  validatorToScriptHash,
} from "@lucid-evolution/lucid";
import { createScalusEvaluator } from "@lucid-evolution/scalus-uplc";
import { midgardContractsFromDeploymentManifest } from "mg-sequencer/services/midgard-contracts.midgard-contracts-from-deployment-manifest";

import { nodeLedger } from "../../src/full-stack/journey.js";
import type { stackNodeTls } from "../../src/full-stack/node-tls.js";
import type { verifyStackRelease } from "../../src/full-stack/release.js";
import { journeyLucid } from "./journey-lucid.js";
import {
  assertJourneyNetwork,
  type JourneyNetwork,
  journeyNetwork,
} from "./journey-network.js";
import { journeyWorkflowChain } from "./live-context.js";
import { NativeLedgerKupmios } from "./native-ledger-kupmios.js";
import { stackDaProducer } from "./stack-da-producer.js";
import { readStackShelleyGenesisText } from "./stack-genesis.js";

/**
 * The stack's node `.env` names of the drill's own keys. Their values are
 * secrets: they are read only to select a wallet and never logged.
 * - `operator`: operator-2's key; the drill signs as operator-2 only while
 *   operator-2's node is stopped.
 * - `ledgerOwner`: owns the L2 inputs the fault transactions spend.
 * - `funding`: pays the drill's L1 fees and operator-2's re-onboarding bonds.
 */
export const STACK_JOURNEY_SEED_ENV = Object.freeze({
  operator: "STACK_OPERATOR2_SEED",
  ledgerOwner: "STACK_DRILL_LEDGER_OWNER_SEED",
  funding: "STACK_DRILL_FUNDING_SEED",
} as const);

export type StackJourneyRole = keyof typeof STACK_JOURNEY_SEED_ENV;

const RUN_ID = /^[A-Za-z0-9][A-Za-z0-9._-]{0,63}$/u;

/** Refuses a run id that is not a short file name. */
export const requireStackJourneyRunId = (runId: string): void => {
  if (!RUN_ID.test(runId))
    throw new Error(
      "Stack journey run id must be a short name of letters, digits, '.', '_' or '-'",
    );
};

export const keyHashOf = (address: string): string => {
  const credential = paymentCredentialOf(address);
  if (credential.type !== "Key")
    throw new Error("Stack journey wallet is not key-controlled");
  return credential.hash;
};

/**
 * Where a stack journey finds what it reads of its stack. Only the stack's
 * watcher under Compose has a `composeProject`; a watcher run as a host
 * process has none.
 */
export type StackJourneyLayout = Readonly<{
  runId: string;
  stackRunDirectory: string;
  directory: string;
  manifestPath: string;
  kupoUrl: string;
  ogmiosUrl: string;
  node: Readonly<{
    socketPath: string;
    binaryPath: string;
    nodeConfigPath: string;
  }>;
  watcher: Readonly<{
    composeProject: string | undefined;
    processConfigPath: string;
  }>;
  proverAddress: string;
  honestOperatorKeyHash: string;
  wallets: Readonly<
    Record<
      StackJourneyRole,
      Readonly<{ seedEnv: string; address: string; keyHash: string }>
    >
  >;
}>;

/** What a stack journey reads of the stack's configuration. */
export type StackJourneySettings = Readonly<{
  /** Our node's HTTP endpoint: its readiness and its `/submit`. */
  endpoint: string;
  /**
   * Where our node's ledger is read (`/utxos`, `/tx-status`): its replica,
   * where the stack runs one beside it; the node itself otherwise.
   */
  readEndpoint?: string;
  /** The stack journey's own wait for our node to commit a transfer. */
  timeoutMs: number;
  journey: Readonly<{ depositLovelace: string; transferLovelace: string }>;
  wallets: Readonly<{ prover?: Readonly<{ minimumLovelace: string }> }>;
  /** Present on a public stack, whose nodes sit behind an ingress. */
  public?: unknown;
}>;

/**
 * Our node as a stack journey reaches it: its ledger read where the stack
 * serves reads, and transfers submitted to the node itself, which holds
 * them through operator-2's shift.
 */
export const stackJourneyNode = (
  settings: Pick<StackJourneySettings, "endpoint" | "readEndpoint">,
) => {
  const readEndpoint = settings.readEndpoint ?? settings.endpoint;
  return Object.freeze({
    endpoint: settings.endpoint,
    readEndpoint,
    ledger: nodeLedger(readEndpoint, settings.endpoint),
  });
};

/**
 * Refuses a deployment whose operator allow-list leaves out either operator
 * the drill needs: our node's (the honest successor) and operator-2's (the
 * drill's faulty producer). They must be two distinct keys.
 */
export const assertStackJourneyOperators = (
  operators: AllowList,
  keyHashes: Readonly<{ honest: string; drill: string }>,
): void => {
  if (keyHashes.honest === keyHashes.drill)
    throw new Error(
      "The drill operator key is our node's own operator key; use operator-2's",
    );
  requireAllowListed("operators", keyHashes.honest, operators);
  requireAllowListed("operators", keyHashes.drill, operators);
};

/**
 * The stack's deployment as the journey trusts it: the finalized manifest of
 * the compiled profile, on the node's network, with the release's blueprint
 * that manifest commits to.
 */
export const readStackJourneyDeployment = async (
  input: Readonly<{
    manifestPath: string;
    blueprintPath: string;
    handshakeMagic: number;
  }>,
) => {
  const manifest = JSON.parse(
    await readFile(input.manifestPath, "utf8"),
  ) as DeploymentManifest;
  const verified = verifyFinalizedDeploymentManifest(manifest);
  assertJourneyNetwork(journeyNetwork(), {
    manifestNetwork: verified.network,
    manifestProfileDigest: verified.deploymentProfileDigest,
    handshakeMagic: input.handshakeMagic,
  });
  const blueprintJson = await readFile(input.blueprintPath, "utf8");
  if (
    createHash("sha256").update(blueprintJson).digest("hex") !==
    manifest.artifacts.blueprintHash
  )
    throw new Error("Stack release blueprint differs from its manifest");
  return { manifest, blueprintJson };
};

const parseOutRef = (role: string, label: string): OutRef => {
  const match = /^([0-9a-f]{64})#(0|[1-9][0-9]*)$/u.exec(label);
  if (match === null)
    throw new Error(`Deployment reference ${role} has an invalid out-ref`);
  return { txHash: match[1]!, outputIndex: Number(match[2]) };
};

/**
 * The manifest's confirmed reference scripts, keyed by contract, each read
 * from L1 at its recorded out-ref and checked to carry the recorded script
 * and its role's authentication token.
 */
export const resolveStackJourneyReferences = async (
  manifest: Pick<DeploymentManifest, "referenceScripts">,
  contractByRole: Readonly<Record<string, string>>,
  utxosByOutRef: (outRefs: OutRef[]) => Promise<UTxO[]>,
): Promise<Map<string, UTxO>> => {
  const entries = Object.entries(manifest.referenceScripts);
  const outRefs = entries.map(([role, reference]) =>
    parseOutRef(role, reference.outRef),
  );
  const found = await utxosByOutRef(outRefs);
  const references = new Map<string, UTxO>();
  entries.forEach(([role, reference], index) => {
    const outRef = outRefs[index]!;
    const contract = contractByRole[role];
    if (contract === undefined)
      throw new Error(`Deployment reference role ${role} names no contract`);
    const matches = found.filter(
      (utxo) =>
        utxo.txHash === outRef.txHash &&
        utxo.outputIndex === outRef.outputIndex,
    );
    const utxo = matches[0];
    if (
      matches.length !== 1 ||
      utxo?.scriptRef == null ||
      validatorToScriptHash(utxo.scriptRef) !== reference.scriptHash ||
      utxo.assets[reference.roleUnit] !== 1n
    )
      throw new Error(
        `Missing or unauthenticated deployment reference ${role}`,
      );
    references.set(contract, utxo);
  });
  return references;
};

/** The slot clock of the stack's network: Preprod's, or a devnet's genesis. */
const stackSlotConfig = async (
  network: JourneyNetwork["network"],
  nodeConfigPath: string,
) => {
  if (network !== "Custom") return { ...SLOT_CONFIG_NETWORK[network] };
  const genesis = JSON.parse(await readStackShelleyGenesisText(nodeConfigPath));
  return {
    zeroTime: Date.parse(genesis.systemStart),
    zeroSlot: 0,
    slotLength: genesis.slotLength * 1000,
  };
};

/**
 * Where in operator-2's shift an attested fault commits.
 * - `lateShift`: `leadMs` before the shift's end, so that our node's shift
 *   starts while the fault is still the tail. The drill refuses an unset
 *   lead.
 * - `inShift`: as soon as staging reaches it, so that the watcher's removal
 *   lands while operator-2 is still scheduled and itself appoints our
 *   operator. For a stack whose watcher removes a fault sooner than the
 *   shortest late-shift lead, where no lead leaves the fault the tail at the
 *   shift's end.
 */
type StackFaultCommitTiming =
  | Readonly<{ kind: "lateShift"; leadMs: number | undefined }>
  | Readonly<{ kind: "inShift" }>;

/**
 * Which operator's node commits the ledger owner's funding deposit.
 * - `ourNode`: operator-2's node may be stopped when the deposit falls due,
 *   so the funding publishes it only where our node commits it and
 *   operator-2 cannot be struck for it (`stackUserEventGate`).
 * - `anyOperator`: every operator's node runs until the deposit is absorbed,
 *   so the funding publishes it at once and whichever operator the
 *   scheduler appoints commits it.
 */
export type StackLedgerOwnerAbsorber = "ourNode" | "anyOperator";

/**
 * What a stack journey takes from the stack it attaches to, wherever that
 * stack runs: its files and endpoints (`layout`), the settings of our node
 * and its journey, its signed watcher release, the drill's own keys and
 * operator-2's DA producer publication manifest.
 */
type StackJourneyAttachment = Readonly<{
  layout: StackJourneyLayout;
  stackConfig: StackJourneySettings;
  nodeTls: ReturnType<typeof stackNodeTls>;
  release: Awaited<ReturnType<typeof verifyStackRelease>>;
  /** The stack watcher's operations endpoint. */
  operationsEndpoint: string;
  /** The release's blueprint, which the manifest commits to. */
  blueprintPath: string;
  /** The drill's seed phrases, by role. They are secrets. */
  seedPhrases: Readonly<Record<StackJourneyRole, string>>;
  daProducerManifest: Parameters<typeof stackDaProducer>[0];
  faultCommit: StackFaultCommitTiming;
  ledgerOwnerAbsorber: StackLedgerOwnerAbsorber;
}>;

/**
 * A stack-mode journey's context over `attachment`: its manifest and L1, the
 * drill's wallets, and operator-2's DA producer. Every role but the
 * adversary is the stack's own service; the drill signs as operator-2.
 */
export const assembleStackJourneyContext = async (
  attachment: StackJourneyAttachment,
) => {
  const { layout, release, blueprintPath } = attachment;
  const network = journeyNetwork();
  const genesis = await readNativeLedgerGenesis({
    network: network.network,
    nodeConfigPath: layout.node.nodeConfigPath,
  });
  const { manifest, blueprintJson } = await readStackJourneyDeployment({
    manifestPath: layout.manifestPath,
    blueprintPath,
    handshakeMagic: genesis.networkMagic,
  });
  const slotConfig = await stackSlotConfig(
    network.network,
    layout.node.nodeConfigPath,
  );
  const provider = new NativeLedgerKupmios(
    layout.kupoUrl,
    layout.ogmiosUrl,
    nativeLedgerAuthoritySource({
      authorityNodeId: "watcher-journey-node",
      binaryPath: layout.node.binaryPath,
      network: network.network,
      nodeConfigPath: layout.node.nodeConfigPath,
      socketPath: layout.node.socketPath,
      timeoutMs: 10_000,
    }),
    // Slow block inclusion must not abort an otherwise healthy shared session.
    { awaitTxTimeoutMs: 10 * 60_000 },
  );
  const references = await resolveStackJourneyReferences(
    manifest,
    DEPLOYMENT_MANIFEST_REFERENCE_SCRIPT_CONTRACT_BY_ROLE,
    (outRefs) => provider.getUtxosByOutRef(outRefs),
  );
  const contracts = midgardContractsFromDeploymentManifest(
    network.network,
    manifest,
    layout.manifestPath,
  );
  const lucidNetwork = {
    kupoUrl: layout.kupoUrl,
    ogmiosUrl: layout.ogmiosUrl,
    customNetwork: { slotConfig },
  };
  const accounts = Object.fromEntries(
    (Object.keys(STACK_JOURNEY_SEED_ENV) as StackJourneyRole[]).map((role) => [
      role,
      {
        seedPhrase: attachment.seedPhrases[role],
        address: layout.wallets[role].address,
      },
    ]),
  ) as Record<StackJourneyRole, { seedPhrase: string; address: string }>;
  const operatorLucid = await journeyLucid(
    provider,
    lucidNetwork,
    createScalusEvaluator(),
  );
  const publisherLucid = await journeyLucid(
    provider,
    lucidNetwork,
    createScalusEvaluator(),
  );
  assertStackJourneyOperators(
    (await readProtocolParams(operatorLucid, contracts.protocolParams.policyId))
      .operatorAllowList,
    {
      honest: layout.honestOperatorKeyHash,
      drill: layout.wallets.operator.keyHash,
    },
  );
  operatorLucid.selectWallet.fromSeed(accounts.operator.seedPhrase);
  publisherLucid.selectWallet.fromSeed(accounts.funding.seedPhrase);
  await mkdir(layout.directory, { recursive: true, mode: 0o700 });
  return {
    mode: "stack" as const,
    /** The journey's own directory in the stack run, as a devnet run directory. */
    runDirectory: layout.directory,
    layout,
    stackConfig: attachment.stackConfig,
    /**
     * The TLS this process trusts to reach the stack's nodes, ours and
     * operator-2's, on a public stack, as the e2e-stack controller does.
     */
    nodeTls: attachment.nodeTls,
    release,
    /** The stack's own watcher, which the journey attaches to and never runs. */
    watcher: Object.freeze({
      ...layout.watcher,
      operationsEndpoint: attachment.operationsEndpoint,
    }),
    customNetwork: { networkMagic: genesis.networkMagic, slotConfig },
    genesisIdentitySha256: genesis.genesisIdentitySha256,
    kupoUrl: layout.kupoUrl,
    ogmiosUrl: layout.ogmiosUrl,
    provider,
    accounts,
    /** Operator-2's DA producer publication to the stack's committee. */
    daProducer: stackDaProducer(attachment.daProducerManifest),
    /** Where in operator-2's shift an attested fault commits. */
    faultCommit: attachment.faultCommit,
    /** Which operator's node commits the ledger owner's funding deposit. */
    ledgerOwnerAbsorber: attachment.ledgerOwnerAbsorber,
    deployment: {
      manifest,
      contracts,
      references,
      blueprintJson,
      blueprintPath,
      operatorLucid,
      publisherLucid,
      chain: journeyWorkflowChain({
        lucid: operatorLucid,
        slotLength: slotConfig.slotLength,
        ogmiosUrl: layout.ogmiosUrl,
      }),
    },
  };
};

export type StackJourneyContext = Awaited<
  ReturnType<typeof assembleStackJourneyContext>
>;
