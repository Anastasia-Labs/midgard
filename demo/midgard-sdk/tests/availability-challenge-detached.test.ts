import {
  Data,
  type RedeemerContext,
  type UTxO,
  validatorToAddress,
  validatorToScriptHash,
} from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import {
  buildDaAvailabilityChallengeDatumPlan,
  daAvailabilityCommitmentHash,
  daAvailabilityParameters,
  DaAvailabilitySpendRedeemer,
  daAvailabilityTerminalAccumulatorAssetName,
  DaAvailabilityTerminalAccumulatorDatum,
  daAvailabilityTrancheAssetName,
  encodeDaAvailabilityChallengeRecord,
  encodeDaAvailabilityTerminalAccumulatorDatum,
  encodeDaAvailabilityTrancheDatum,
} from "../src/availability-challenge.js";
import {
  createDaAvailabilityChallengeSnapshotReader,
  type DaAvailabilityDeployment,
  listDaAvailabilityDetachedChallenges,
} from "../src/availability-challenge-transactions.js";
import {
  CorrectionLockDatum,
  correctionLockUnit,
} from "../src/correction-lock.js";
import { HUB_ORACLE_ASSET_NAME } from "../src/hub-oracle.js";
import {
  EMPTY_HEADER_TRANSITION_COMMITMENTS,
  StateQueueNode,
} from "../src/ledger-state.js";
import {
  encodeLinkedListNodeView,
  STATE_QUEUE_NODE_ASSET_NAME_PREFIX,
} from "../src/linked-list.js";
import {
  detachTerminal,
  removedDaAvailabilityTerminalUnit,
} from "../src/state-queue.detach-terminal.js";
import {
  STATE_QUEUE_ROOT_ASSET_NAME,
  type StateQueueUTxO,
} from "../src/state-queue.js";
import {
  build,
  DEPLOYMENT,
  HEADER,
  OUT_REF,
  OWNER,
  parameterInput,
} from "./availability-challenge.publication-transaction-bytes.js";

const script = { type: "PlutusV3", script: "49480100002221200102" } as const;
const address = validatorToAddress("Custom", script);
const policy = validatorToScriptHash(script);
const parameters = daAvailabilityParameters(parameterInput({}));
const commitment = build(16);
const queuePolicy = "ab".repeat(28);
const deployment = {
  hubOraclePolicyId: DEPLOYMENT,
  parameters,
  contracts: {
    availabilityChallenge: { policyId: policy, spendingScriptAddress: address },
    stateQueue: { policyId: queuePolicy, spendingScriptAddress: address },
    correctionLock: { spendingScriptAddress: address },
  },
} as DaAvailabilityDeployment;
const utxo = (
  outputIndex: number,
  unit: string,
  datum: string,
  lovelace = 2_000_000n,
): UTxO => ({
  txHash: "77".repeat(32),
  outputIndex,
  address,
  assets: { [unit]: 1n, lovelace },
  datum,
});
const hub = utxo(0, DEPLOYMENT + HUB_ORACLE_ASSET_NAME, Data.void());
const spendingRef = { ...utxo(1, "", Data.void()), scriptRef: script };
const root = utxo(
  2,
  queuePolicy + STATE_QUEUE_ROOT_ASSET_NAME,
  encodeLinkedListNodeView({
    key: "Empty",
    next: "Empty",
    data: Data.from(Data.void()),
  }),
);
const correction = utxo(
  3,
  correctionLockUnit(DEPLOYMENT),
  Data.to("Idle", CorrectionLockDatum),
);

const challenge = (index: number, detached: boolean) => {
  const plan = buildDaAvailabilityChallengeDatumPlan({
    commitment,
    challengerFundingOutRef: { ...OUT_REF, outputIndex: BigInt(index) },
    challenger: OWNER,
    openedAt: 1_000n,
    parameters,
  });
  const name = plan.challengeAssetName;
  const terminal = utxo(
    index + 1,
    policy + daAvailabilityTerminalAccumulatorAssetName(name),
    encodeDaAvailabilityTerminalAccumulatorDatum({
      ...plan.terminalAccumulator,
      detached,
    }),
    plan.terminalAccumulatorFundingLovelace,
  );
  const record = utxo(
    index,
    policy + name,
    encodeDaAvailabilityChallengeRecord(plan.record, parameters),
    plan.recordLovelace,
  );
  const tranche = utxo(
    index + 2,
    policy +
      daAvailabilityTrancheAssetName({
        challengeAssetName: name,
        trancheIndex: 0,
      }),
    encodeDaAvailabilityTrancheDatum(plan.trancheThreads[0]!),
    plan.trancheFunding[0]!.initialLovelace,
  );
  return { name, terminal, record, tranche, plan };
};
const attached = challenge(7, false);
const detached = challenge(11, true);
const zero = "00".repeat(32);
const data = Data.castTo(
  {
    header: {
      ...EMPTY_HEADER_TRANSITION_COMMITMENTS,
      prevUtxosRoot: zero,
      utxosRoot: zero,
      withdrawalsRoot: zero,
      transactionsRoot: zero,
      depositsRoot: zero,
      startTime: 0n,
      endTime: 1n,
      blockSlot: 1n,
      expectedNetworkId: 0n,
      minFeeA: 1n,
      minFeeB: 1n,
      totalFees: 0n,
      prevHeaderHash: "aa".repeat(28),
      operatorVkey: OWNER,
      protocolVersion: 1n,
    },
    block_time: 1n,
    da_commitment: daAvailabilityCommitmentHash(commitment),
    availability_challenge: {
      Challenged: { challenge_asset_name: attached.name },
    },
    proven_fraud: null,
  },
  StateQueueNode,
);
const datum = { key: { Key: { key: HEADER } }, next: "Empty", data } as const;
const assetName = STATE_QUEUE_NODE_ASSET_NAME_PREFIX + HEADER;
const node: StateQueueUTxO = {
  datum,
  assetName,
  utxo: utxo(4, queuePolicy + assetName, encodeLinkedListNodeView(datum)),
};

describe("queue removal with an independent open challenge", () => {
  it("retains every terminal field and exact assets, and points to the terminal output and Hub", () => {
    const unit = removedDaAvailabilityTerminalUnit(node, policy);
    expect(attached.terminal.assets[unit!]).toBe(1n);
    const leg = detachTerminal(node, hub, attached.terminal, spendingRef)!;
    expect(leg.output.assets).toEqual(attached.terminal.assets);
    expect(
      Data.from(leg.output.datum, DaAvailabilityTerminalAccumulatorDatum),
    ).toEqual({ ...attached.plan.terminalAccumulator, detached: true });
    const ctx = {
      ownPurpose: { tag: "spend", input: attached.terminal },
      referenceInputs: [spendingRef, hub],
      outputs: [root, correction, leg.output],
    } as unknown as RedeemerContext;
    expect(Data.from(leg.redeemer(ctx), DaAvailabilitySpendRedeemer)).toEqual({
      DetachTerminal: {
        hub_oracle_ref_input_index: 0n,
        terminal_output_index: 2n,
      },
    });
    expect(() => detachTerminal(node, hub)).toThrow();
    expect(() =>
      detachTerminal(node, hub, detached.terminal, spendingRef),
    ).toThrow();
    expect(() =>
      detachTerminal(
        node,
        hub,
        {
          ...attached.terminal,
          assets: { ...attached.terminal.assets, lovelace: 1n },
        },
        spendingRef,
      ),
    ).toThrow();
  });
  it("distinguishes a same-header re-append from the detached challenge, including its unsettled tranche", async () => {
    const availabilityUtxos = [
      attached.record,
      attached.terminal,
      attached.tranche,
      detached.terminal,
      detached.tranche,
      detached.record,
    ];
    expect(
      listDaAvailabilityDetachedChallenges(deployment, availabilityUtxos),
    ).toEqual([{ headerHash: HEADER, challengeAssetName: detached.name }]);
    const read = createDaAvailabilityChallengeSnapshotReader(deployment, {
      stateQueueUtxos: [root, node.utxo],
      availabilityUtxos,
      correctionLockUtxos: [correction],
    });
    const current = await read(HEADER);
    expect(current.record).toBe(attached.record);
    expect(current.queue?.utxo).toBe(node.utxo);
    const previous = await read(HEADER, detached.name);
    expect(previous.queue).toBeUndefined();
    expect(previous.record).toBe(detached.record);
    expect(previous.terminalDatum?.detached).toBe(true);
    expect(previous.tranches.map((t) => t.utxo)).toEqual([detached.tranche]);
    await expect(read(HEADER, attached.name)).rejects.toThrow(
      /detachment mismatch/,
    );
  });
});
