import { createHash } from "node:crypto";
import { mkdir, mkdtemp, readFile, writeFile } from "node:fs/promises";
import { join, resolve } from "node:path";

import { deploymentManifestHubOraclePolicyId } from "@al-ft/midgard-core/deployment-manifest-identity";
import { fraudSlashFeeLovelace } from "@al-ft/midgard-fault-proofs/remove-fraudulent-block";
import { eventKeyOfId } from "@al-ft/midgard-l1-follower/events";
import {
  ACTIVE_OPERATOR_NODE_ASSET_NAME_PREFIX,
  FRAUD_PROOF_CATALOGUE_CATEGORY_IDS,
  FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER,
  OutputReference,
  RETIRED_OPERATOR_NODE_ASSET_NAME_PREFIX,
  STATE_QUEUE_NODE_ASSET_NAME_PREFIX,
} from "@al-ft/midgard-sdk/core";
import { STATE_QUEUE_ROOT_ASSET_NAME } from "@al-ft/midgard-sdk/state-queue";
import { credentialToAddress, Data } from "@lucid-evolution/lucid";
import { watcherComputationThreadPolicyId } from "mg-challenger";
import { makeFinalizedDeploymentManifestFixture } from "mg-sequencer/tests/helpers/finalized-deployment-manifest";

import { loadLocalAuthorityDeployment } from "../src/commands/e2e-state-correction-local-authority.js";
import {
  hex28,
  hex32,
  makeSimLedger,
} from "./e2e-state-correction-runner.sim-ledger.js";

const DURABLE_TEST_ROOT = process.env.MIDGARD_TEST_STORAGE_ROOT ?? "/var/tmp";

const sha256 = (value: string | Uint8Array): string =>
  createHash("sha256").update(value).digest("hex");

export const setupFullRunFixture = async ({
  tempDirs,
  leaveExtraQueuedHeader = false,
  refuseOneFamily = false,
}: {
  readonly tempDirs: string[];
  readonly leaveExtraQueuedHeader?: boolean;
  readonly refuseOneFamily?: boolean;
}) => {
  const root = await mkdtemp(
    join(DURABLE_TEST_ROOT, "midgard-state-correction-runner-"),
  );
  tempDirs.push(root);
  const runDirectory = join(root, "stack-run");
  const outDir = join(root, "bundle-out");
  const journeysDir = join(runDirectory, "work/journeys");
  await mkdir(journeysDir, { recursive: true });

  const blueprintPath = resolve(
    import.meta.dirname,
    "../../../onchain/aiken/plutus.json",
  );
  const blueprintBytes = await readFile(blueprintPath);
  const blueprintHash = sha256(blueprintBytes);
  const manifest = await makeFinalizedDeploymentManifestFixture({
    blueprintHash,
  });
  const manifestPath = join(runDirectory, "deployment-manifest.json");
  await writeFile(manifestPath, JSON.stringify(manifest, null, 2), "utf8");

  const hubOraclePolicyId = deploymentManifestHubOraclePolicyId(manifest);
  const deployment = await loadLocalAuthorityDeployment(manifestPath);
  const contractScriptHashes = Object.fromEntries(
    Object.entries(manifest.contracts).map(([name, contract]) => [
      name,
      contract.scriptHash,
    ]),
  );
  const computationThreadPolicyId = watcherComputationThreadPolicyId({
    contractScriptHashes,
    blueprint: JSON.parse(blueprintBytes.toString("utf8")) as unknown,
  });
  const fraudProofPolicyId = manifest.contracts.fraudProofMint!.scriptHash;
  const withdrawalPolicyId = manifest.contracts.withdrawalMint!.scriptHash;
  const payoutPolicyId = manifest.contracts.payoutMint!.scriptHash;

  const runId = "state-correction-runner-e2e";
  const ledger = makeSimLedger();

  // State-queue permanent root UTxO (`MIDGARD_CONFIRMED_STATE`) — drained queue has depth 0.
  ledger.addTx({
    txHash: hex32(10),
    feeLovelace: "200000",
    inputs: [],
    referenceInputs: [],
    outputs: [
      {
        address: deployment.stateQueueAddress,
        lovelace: "2000000",
        assets: {
          [`${deployment.stateQueuePolicyId}${STATE_QUEUE_ROOT_ASSET_NAME}`]:
            "1",
        },
      },
    ],
  });

  if (leaveExtraQueuedHeader) {
    ledger.addTx({
      txHash: hex32(11),
      feeLovelace: "200000",
      inputs: [],
      referenceInputs: [],
      outputs: [
        {
          address: deployment.stateQueueAddress,
          lovelace: "2000000",
          assets: {
            [`${deployment.stateQueuePolicyId}${STATE_QUEUE_NODE_ASSET_NAME_PREFIX}${hex28(777)}`]:
              "1",
          },
        },
      ],
    });
  }

  // Confirmed withdrawal -> reserve -> payoutInit -> payoutAdd -> payoutConclude chain.
  const depositEventId = Data.to(
    { transactionId: hex32(98), outputIndex: 0n },
    OutputReference,
  );
  const withdrawalEventId = Data.to(
    { transactionId: hex32(99), outputIndex: 0n },
    OutputReference,
  );
  const withdrawalAssetName = eventKeyOfId(
    Buffer.from(withdrawalEventId, "hex"),
  ).toString("hex");
  const payoutDestination = credentialToAddress("Preprod", {
    type: "Key",
    hash: hex28(801),
  });
  const withdrawalOrderTxHash = hex32(100);
  const reserveTxHash = hex32(101);
  const payoutInitTxHash = hex32(102);
  const payoutAddTxHash = hex32(103);
  const payoutConcludeTxHash = hex32(104);

  ledger.addTx({
    txHash: withdrawalOrderTxHash,
    feeLovelace: "200000",
    inputs: [],
    referenceInputs: [],
    outputs: [
      {
        address: "addr_test1wwithdrawalorder",
        lovelace: "2000000",
        assets: { [`${withdrawalPolicyId}${withdrawalAssetName}`]: "1" },
      },
    ],
  });
  ledger.addTx({
    txHash: reserveTxHash,
    feeLovelace: "200000",
    inputs: [],
    referenceInputs: [],
    outputs: [
      {
        address: deployment.reserveAddress,
        lovelace: "50000000",
        assets: {},
        spentBy: {
          txHash: payoutAddTxHash,
          slot: 10_080,
          blockHash: hex32(0x9004),
        },
      },
      {
        address: deployment.reserveAddress,
        lovelace: "20000000",
        assets: {},
      },
    ],
  });
  ledger.addTx({
    txHash: payoutInitTxHash,
    feeLovelace: "200000",
    inputs: [`${withdrawalOrderTxHash}#0`],
    referenceInputs: [],
    outputs: [
      {
        address: "addr_test1wpayout",
        lovelace: "2000000",
        assets: { [`${payoutPolicyId}${withdrawalAssetName}`]: "1" },
        spentBy: {
          txHash: payoutAddTxHash,
          slot: 10_080,
          blockHash: hex32(0x9004),
        },
      },
    ],
  });
  ledger.addTx({
    txHash: payoutAddTxHash,
    feeLovelace: "200000",
    inputs: [`${payoutInitTxHash}#0`, `${reserveTxHash}#0`],
    referenceInputs: [],
    outputs: [
      {
        address: "addr_test1wpayout",
        lovelace: "5000000",
        assets: { [`${payoutPolicyId}${withdrawalAssetName}`]: "1" },
        spentBy: {
          txHash: payoutConcludeTxHash,
          slot: 10_100,
          blockHash: hex32(0x9005),
        },
      },
      {
        address: deployment.reserveAddress,
        lovelace: "47000000",
        assets: {},
      },
    ],
  });
  ledger.addTx({
    txHash: payoutConcludeTxHash,
    feeLovelace: "200000",
    inputs: [`${payoutAddTxHash}#0`],
    referenceInputs: [],
    outputs: [
      {
        address: payoutDestination,
        lovelace: "3000000",
        assets: {},
      },
    ],
  });

  await writeFile(
    join(runDirectory, "stack-journal.json"),
    JSON.stringify(
      {
        runId,
        steps: {
          "cycle-0-deposit": {
            status: "complete",
            data: { eventId: depositEventId },
          },
          "cycle-0-withdrawal": {
            status: "complete",
            data: {
              eventId: withdrawalEventId,
              txHash: payoutConcludeTxHash,
              outputIndex: 0,
              address: payoutDestination,
              assets: { lovelace: "3000000" },
            },
          },
        },
      },
      null,
      2,
    ),
    "utf8",
  );

  // Stage all 52 launch-scope families + forced invalid-marked-valid drill on simulated L1.
  const proverCredential = hex28(901);
  const proverAddress = credentialToAddress("Preprod", {
    type: "Key",
    hash: proverCredential,
  });
  const bondLovelace = deployment.economicsPolicy.requiredBondLovelace;
  const slashFeeBigInt = fraudSlashFeeLovelace(
    deployment.economicsPolicy,
    BigInt(bondLovelace),
  );
  if (slashFeeBigInt === null) {
    throw new Error("test fixture bond cannot cover release slash policy");
  }
  const slashFeeLovelace = slashFeeBigInt.toString();
  const rewardLovelace = deployment.economicsPolicy.fraudProverRewardLovelace;

  let txOrdinal = 1_000;
  const stageFamilyOnLedger = async ({
    dirName,
    familyId,
    index,
    useRetiredBond,
    executionPolicy = "authenticated-inclusion",
  }: {
    readonly dirName: string;
    readonly familyId: (typeof FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER)[number];
    readonly index: number;
    readonly useRetiredBond: boolean;
    readonly executionPolicy?: string;
  }) => {
    const headerHash = hex28(200 + index);
    const successorHeaderHash = hex28(400 + index);
    const operatorCredential = hex28(600 + index);
    const threadUnit = `${computationThreadPolicyId}${hex28(1000 + index).slice(0, 16)}`;
    const proofUnit = `${fraudProofPolicyId}${FRAUD_PROOF_CATALOGUE_CATEGORY_IDS[familyId]}${headerHash}`;

    const bondTxHash = hex32(txOrdinal++);
    const initTxHash = hex32(txOrdinal++);
    const stepTxHash = hex32(txOrdinal++);
    const proofTokenTxHash = hex32(txOrdinal++);
    const removalTxHash = hex32(txOrdinal++);

    const bondAddress = useRetiredBond
      ? deployment.retiredOperatorsAddress
      : deployment.activeOperatorsAddress;
    const bondUnit = useRetiredBond
      ? `${deployment.retiredOperatorsPolicyId}${RETIRED_OPERATOR_NODE_ASSET_NAME_PREFIX}${operatorCredential}`
      : `${deployment.activeOperatorsPolicyId}${ACTIVE_OPERATOR_NODE_ASSET_NAME_PREFIX}${operatorCredential}`;

    ledger.addTx({
      txHash: bondTxHash,
      feeLovelace: "200000",
      inputs: [],
      referenceInputs: [],
      outputs: [
        {
          address: bondAddress,
          lovelace: bondLovelace,
          assets: { [bondUnit]: "1" },
          spentBy: {
            txHash: removalTxHash,
            slot: 99_999,
            blockHash: hex32(0x9999),
          },
        },
      ],
    });
    ledger.addTx({
      txHash: initTxHash,
      feeLovelace: "200000",
      inputs: [],
      referenceInputs: [],
      outputs: [
        {
          address: "addr_test1wthread",
          lovelace: "2000000",
          assets: { [threadUnit]: "1" },
          spentBy: {
            txHash: stepTxHash,
            slot: 99_998,
            blockHash: hex32(0x9998),
          },
        },
      ],
    });
    ledger.addTx({
      txHash: stepTxHash,
      feeLovelace: "200000",
      inputs: [`${initTxHash}#0`],
      referenceInputs: [],
      outputs: [
        {
          address: "addr_test1wthread",
          lovelace: "2000000",
          assets: { [threadUnit]: "1" },
          spentBy: {
            txHash: proofTokenTxHash,
            slot: 99_997,
            blockHash: hex32(0x9997),
          },
        },
      ],
    });
    ledger.addTx({
      txHash: proofTokenTxHash,
      feeLovelace: "200000",
      inputs: [`${stepTxHash}#0`],
      referenceInputs: [],
      outputs: [
        {
          address: "addr_test1wfraudproof",
          lovelace: "2000000",
          assets: { [proofUnit]: "1" },
        },
      ],
    });
    ledger.addTx({
      txHash: removalTxHash,
      feeLovelace: slashFeeLovelace,
      inputs: [`${bondTxHash}#0`],
      referenceInputs: [`${proofTokenTxHash}#0`],
      outputs: [
        {
          address: proverAddress,
          lovelace: rewardLovelace,
          assets: {},
        },
      ],
    });

    const familyDir = join(journeysDir, dirName);
    await mkdir(familyDir, { recursive: true });
    await writeFile(
      join(familyDir, "result.json"),
      JSON.stringify(
        {
          status: "passed",
          executionPolicy,
          category: familyId,
          hubOraclePolicyId,
          proverAddress,
          successor: successorHeaderHash,
          completion: {
            category: familyId,
            headerHash,
            proofToken: {
              unit: proofUnit,
              outRef: `${proofTokenTxHash}#0`,
              createdByTxHash: proofTokenTxHash,
            },
            correction: {
              removalTxHash,
              removedStateQueueOutRef: `${hex32(500 + index)}#0`,
            },
            economics: {
              operatorBondInputOutRef: `${bondTxHash}#0`,
              operatorBondInputLovelace: bondLovelace,
              slashTxHash: removalTxHash,
              slashedLovelace: slashFeeLovelace,
              proverRewardOutputOutRef: `${removalTxHash}#0`,
              proverRewardLovelace: rewardLovelace,
            },
          },
        },
        null,
        2,
      ),
      "utf8",
    );
  };

  for (const [
    index,
    familyId,
  ] of FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER.entries()) {
    await stageFamilyOnLedger({
      dirName: familyId === "transitionTrace" ? "transition-trace" : familyId,
      familyId,
      index,
      useRetiredBond: index % 7 === 0,
      executionPolicy:
        refuseOneFamily && index === 2
          ? "committee-refusal"
          : "authenticated-inclusion",
    });
  }
  await stageFamilyOnLedger({
    dirName: "forced-invalid-marked-valid",
    familyId: "zeroInput",
    index: 99,
    useRetiredBond: false,
  });

  const extraDepth = deployment.finalityPolicy.confirmationDepth + 5;
  return {
    runId,
    hubOraclePolicyId,
    runDirectory,
    manifestPath,
    blueprintPath,
    outDir,
    journeysDir,
    deployment,
    captureClient: ledger.makeCaptureClient(extraDepth),
    liveAuthoritySource: ledger.makeLiveAuthoritySource(extraDepth),
  };
};
