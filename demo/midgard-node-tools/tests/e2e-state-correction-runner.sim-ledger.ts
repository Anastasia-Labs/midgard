import { STATE_QUEUE_NODE_ASSET_NAME_PREFIX } from "@al-ft/midgard-sdk/core";

import type {
  LiveEconomicTransaction,
  LiveKupoOutput,
} from "../src/commands/e2e-state-correction-local-authority.fetch-json.js";
import type { LocalKupmiosStateCorrectionSource } from "../src/commands/e2e-state-correction-local-authority.js";
import type { StateCorrectionL1CaptureClient } from "../src/commands/e2e-state-correction-runner.l1-observations.js";

export const hex32 = (ordinal: number): string =>
  ordinal.toString(16).padStart(64, "0");

export const hex28 = (ordinal: number): string =>
  ordinal.toString(16).padStart(56, "0");

type SimKupoMatch = {
  readonly transaction_id: string;
  readonly output_index: number;
  readonly address: string;
  readonly value: {
    readonly coins: number | string;
    readonly assets: Record<string, number | string>;
  };
  readonly created_at: {
    readonly slot_no: number;
    readonly header_hash: string;
  };
  readonly spent_at: {
    readonly slot_no: number;
    readonly header_hash: string;
    readonly transaction_id: string;
  } | null;
};

type SimLedgerTx = {
  readonly txHash: string;
  readonly blockSlot: number;
  readonly blockHash: string;
  readonly blockHeight: number;
  readonly feeLovelace: string;
  readonly inputs: readonly string[];
  readonly referenceInputs: readonly string[];
  readonly outputs: readonly {
    readonly address: string;
    readonly lovelace: string;
    readonly assets: Record<string, string>;
    readonly spentBy?: {
      readonly txHash: string;
      readonly slot: number;
      readonly blockHash: string;
    };
  }[];
};

const toKupoAssetKey = (unit: string): string =>
  unit.length > 56 ? `${unit.slice(0, 56)}.${unit.slice(56)}` : unit;

export const makeSimLedger = () => {
  const txs = new Map<string, SimLedgerTx>();
  let nextSlot = 10_000;
  let nextHeight = 1_000;
  let nextBlockOrd = 1;

  const addTx = (
    tx: Omit<SimLedgerTx, "blockSlot" | "blockHash" | "blockHeight">,
  ): SimLedgerTx => {
    const slot = (nextSlot += 20);
    const height = (nextHeight += 1);
    const blockHash = hex32(0x9000 + nextBlockOrd++);
    const full: SimLedgerTx = {
      ...tx,
      blockSlot: slot,
      blockHash,
      blockHeight: height,
    };
    txs.set(tx.txHash, full);
    return full;
  };

  const toMatches = (tx: SimLedgerTx): SimKupoMatch[] =>
    tx.outputs.map((output, outputIndex) => ({
      transaction_id: tx.txHash,
      output_index: outputIndex,
      address: output.address,
      value: {
        coins: Number(output.lovelace),
        assets: Object.fromEntries(
          Object.entries(output.assets).map(([unit, qty]) => [
            toKupoAssetKey(unit),
            Number(qty),
          ]),
        ),
      },
      created_at: { slot_no: tx.blockSlot, header_hash: tx.blockHash },
      spent_at:
        output.spentBy === undefined
          ? null
          : {
              slot_no: output.spentBy.slot,
              header_hash: output.spentBy.blockHash,
              transaction_id: output.spentBy.txHash,
            },
    }));

  const toLiveOutput = (
    tx: SimLedgerTx,
    outputIndex: number,
  ): LiveKupoOutput => {
    const output = tx.outputs[outputIndex]!;
    return {
      txHash: tx.txHash,
      outputIndex,
      address: output.address,
      lovelace: output.lovelace,
      spent: output.spentBy !== undefined,
      assets: output.assets,
    };
  };

  const toEconomicTx = (tx: SimLedgerTx): LiveEconomicTransaction => ({
    feeLovelace: tx.feeLovelace,
    inputs: tx.inputs,
    referenceInputs: tx.referenceInputs,
    outputs: tx.outputs.map(({ address, lovelace, assets }) => ({
      address,
      lovelace,
      assets,
    })),
  });

  const allMatches = (): SimKupoMatch[] => [...txs.values()].flatMap(toMatches);

  const tip = (extraDepth: number) => ({
    slot: (nextSlot + extraDepth * 20).toString(),
    blockHash: hex32(0xeeee),
    height: nextHeight + extraDepth,
  });

  const makeCaptureClient = (
    extraDepth: number,
  ): StateCorrectionL1CaptureClient => ({
    fetchKupoMatches: async (pattern) => {
      const [pathPart, queryPart = ""] = pattern.split("?");
      const unspentOnly = queryPart.split("&").includes("unspent");
      const filterSpent = (matches: SimKupoMatch[]) =>
        unspentOnly ? matches.filter((m) => m.spent_at === null) : matches;

      if (pathPart!.startsWith("*@")) {
        const txHash = pathPart!.slice(2);
        const tx = txs.get(txHash);
        return filterSpent(tx === undefined ? [] : toMatches(tx));
      }
      if (pathPart!.includes("@")) {
        const [indexText, txHash] = pathPart!.split("@");
        const tx = txs.get(txHash!);
        if (tx === undefined) return [];
        const match = toMatches(tx).find(
          (entry) => entry.output_index === Number(indexText),
        );
        return filterSpent(match === undefined ? [] : [match]);
      }
      if (pathPart!.includes(".")) {
        const [policyId, assetName] = pathPart!.split(".");
        const normalizedTarget = `${policyId!}${assetName!}`;
        return filterSpent(
          allMatches().filter((match) =>
            Object.keys(match.value.assets).some(
              (key) => key.replaceAll(".", "") === normalizedTarget,
            ),
          ),
        );
      }
      return filterSpent(
        allMatches().filter((match) => match.address === pathPart),
      );
    },
    fetchOgmiosBlock: async (txHash) => {
      const tx = txs.get(txHash);
      if (tx === undefined) {
        throw new Error(`simulated Ogmios has no transaction ${txHash}`);
      }
      return {
        raw: {
          jsonrpc: "2.0",
          method: "nextBlock",
          result: {
            direction: "forward",
            block: {
              id: tx.blockHash,
              slot: tx.blockSlot,
              height: tx.blockHeight,
              transactions: [{ id: tx.txHash }],
            },
          },
        },
        blockHeight: tx.blockHeight,
        point: { slot: tx.blockSlot.toString(), blockHash: tx.blockHash },
        economicTx: toEconomicTx(tx),
      };
    },
    fetchOgmiosTip: async () => {
      const current = tip(extraDepth);
      return {
        raw: {
          jsonrpc: "2.0",
          method: "queryNetwork/tip",
          result: {
            id: current.blockHash,
            slot: Number(current.slot),
            height: current.height,
          },
        },
        tip: current,
      };
    },
  });

  const makeLiveAuthoritySource = (
    extraDepth: number,
  ): LocalKupmiosStateCorrectionSource => ({
    observeTransaction: async ({ txHash }) => {
      const tx = txs.get(txHash);
      if (tx === undefined) {
        throw new Error(`simulated live authority has no tx ${txHash}`);
      }
      const current = tip(extraDepth);
      const includedAt = {
        slot: tx.blockSlot.toString(),
        blockHash: tx.blockHash,
      };
      return {
        kupoIncludedAt: includedAt,
        ogmiosIncludedAt: includedAt,
        liveTip: current,
        confirmationDepth: current.height - tx.blockHeight + 1,
      };
    },
    observeOutput: async ({ txHash, outputIndex }) => {
      const tx = txs.get(txHash);
      if (tx === undefined || tx.outputs[outputIndex] === undefined) {
        return null;
      }
      return toLiveOutput(tx, outputIndex);
    },
    observeEconomicTransaction: async ({ txHash }) => {
      const tx = txs.get(txHash);
      if (tx === undefined) {
        throw new Error(
          `simulated live authority has no economic tx ${txHash}`,
        );
      }
      return toEconomicTx(tx);
    },
    observeUnspentAddress: async ({ address }) =>
      [...txs.values()].flatMap((tx) =>
        tx.outputs
          .map((_, outputIndex) => toLiveOutput(tx, outputIndex))
          .filter((output) => !output.spent && output.address === address),
      ),
    observeStateQueue: async ({ address, policyId }) => {
      const blockPrefix = `${policyId}${STATE_QUEUE_NODE_ASSET_NAME_PREFIX}`;
      const unspent = [...txs.values()].flatMap((tx) =>
        tx.outputs
          .map((_, outputIndex) => toLiveOutput(tx, outputIndex))
          .filter((output) => !output.spent && output.address === address),
      );
      return {
        depth: unspent.filter((output) =>
          Object.entries(output.assets).some(
            ([unit, qty]) => unit.startsWith(blockPrefix) && qty === "1",
          ),
        ).length,
      };
    },
    observeTip: async () => tip(extraDepth),
    observeDatabase: async () => ({ pendingFinalizations: 0 }),
  });

  return { addTx, makeCaptureClient, makeLiveAuthoritySource };
};
