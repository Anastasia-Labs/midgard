/** Run-shared deploy-prefix snapshot for `makeFaultProofEmulatorHarness`.
 *
 * Parameterizing hundreds of validators (`buildMinimalFaultProofContracts`) and
 * seeding the initial harness ledger takes several seconds per call. When a
 * caller uses default accounts/time/evaluator options, the pre-block deploy
 * prefix (emulator ledger/chain/clock, parameterized contracts, catalogue, and
 * placed reference scripts) is built once per Vitest run per
 * `(blueprintPath, contractOptions, proverLovelace, chunkedVerify, authMs)` via
 * `loadOrCreateRunSharedFixture`, and restored into a fresh `Emulator` + fresh
 * `Lucid` instances in milliseconds. */
import { createHash } from "node:crypto";

import { loadOrCreateRunSharedFixture } from "@al-ft/midgard-test-support/run-shared-fixtures";
import {
  Emulator,
  type EmulatorAccount,
  Lucid,
  type UTxO,
} from "@lucid-evolution/lucid";

import { resolveProverSigner } from "../../../src/runtime.resolve-prover-signer.js";
import {
  alwaysSucceedsBlueprintPath,
  network,
  readEmulatorBlueprint,
  realBlueprintPath,
} from "./blueprints.js";
import type { FaultProofEmulatorHarness } from "./harness.js";
import { EMULATOR_PROTOCOL_PARAMETERS } from "./protocol-parameters.js";

export type HarnessSnapshotData = Readonly<{
  accounts: Readonly<{
    funder: EmulatorAccount;
    prover: EmulatorAccount;
    publisher: EmulatorAccount;
  }>;
  emulator: Readonly<{
    ledger: Emulator["ledger"];
    chain: Emulator["chain"];
    datumTable: Emulator["datumTable"];
    blockHeight: number;
    slot: number;
    time: number;
    treasury: bigint;
  }>;
  slotConfig: Readonly<{
    zeroTime: number;
    zeroSlot: number;
    slotLength: number;
  }>;
  nonceUtxo: UTxO;
  contracts: Omit<
    FaultProofEmulatorHarness["contracts"],
    "referenceScriptPublisher"
  >;
  catalogue: FaultProofEmulatorHarness["catalogue"];
  witnessReferenceScripts: FaultProofEmulatorHarness["witnessReferenceScripts"];
  faultProofReferenceScripts: FaultProofEmulatorHarness["faultProofReferenceScripts"];
}>;

const canonicalValue = (value: unknown): unknown => {
  if (typeof value === "bigint") return `${value.toString()}n`;
  if (Array.isArray(value)) return value.map(canonicalValue);
  if (value !== null && typeof value === "object") {
    return Object.fromEntries(
      Object.keys(value as Record<string, unknown>)
        .sort()
        .map((key) => [
          key,
          canonicalValue((value as Record<string, unknown>)[key]),
        ]),
    );
  }
  return value;
};

export const harnessSnapshotKey = (input: {
  readonly contractOptions: Record<string, unknown>;
  readonly proverLovelace: bigint;
  readonly chunkedVerify: boolean;
  readonly authMs: number | undefined;
}): string =>
  `fp-harness-${createHash("sha256")
    .update(
      JSON.stringify(
        canonicalValue({
          realBlueprintPath,
          alwaysSucceedsBlueprintPath,
          ...input,
        }),
      ),
    )
    .digest("hex")
    .slice(0, 24)}`;

/** In-process memo so repeated calls in one file skip disk I/O and v8 decode. */
const inProcessSnapshots = new Map<string, Promise<HarnessSnapshotData>>();

export const loadOrCreateHarnessSnapshot = async (
  key: string,
  create: () => Promise<HarnessSnapshotData>,
): Promise<HarnessSnapshotData> => {
  let pending = inProcessSnapshots.get(key);
  if (pending === undefined) {
    pending = loadOrCreateRunSharedFixture(key, async () => ({
      shared: await create(),
      created: undefined,
    })).then(
      ({ shared }) => shared,
      (cause) => {
        inProcessSnapshots.delete(key);
        throw cause;
      },
    );
    inProcessSnapshots.set(key, pending);
  }
  return await pending;
};

export const captureHarnessSnapshot = (
  harness: FaultProofEmulatorHarness,
  accounts: HarnessSnapshotData["accounts"],
): HarnessSnapshotData => {
  const { referenceScriptPublisher: _publisher, ...serializableContracts } =
    harness.contracts;
  void _publisher;
  const slotConfig = harness.funderLucid.config().slotConfig;
  if (slotConfig === undefined) {
    throw new Error("harness snapshot requires initialized Lucid slotConfig");
  }
  return {
    accounts,
    emulator: {
      ledger: structuredClone(harness.emulator.ledger),
      chain: structuredClone(harness.emulator.chain),
      datumTable: structuredClone(harness.emulator.datumTable),
      blockHeight: harness.emulator.blockHeight,
      slot: harness.emulator.slot,
      time: harness.emulator.time,
      treasury: harness.emulator.treasury,
    },
    slotConfig: {
      zeroTime: slotConfig.zeroTime,
      zeroSlot: slotConfig.zeroSlot,
      slotLength: slotConfig.slotLength,
    },
    nonceUtxo: harness.nonceUtxo,
    contracts: serializableContracts,
    catalogue: harness.catalogue,
    witnessReferenceScripts: harness.witnessReferenceScripts,
    faultProofReferenceScripts: harness.faultProofReferenceScripts,
  };
};

export const restoreHarnessSnapshot = async (
  snapshot: HarnessSnapshotData,
): Promise<FaultProofEmulatorHarness> => {
  const cloned = structuredClone(snapshot);
  const realBlueprint = readEmulatorBlueprint(realBlueprintPath);
  const alwaysBlueprint = readEmulatorBlueprint(alwaysSucceedsBlueprintPath);
  const emulator = new Emulator([], EMULATOR_PROTOCOL_PARAMETERS);
  emulator.ledger = cloned.emulator.ledger;
  emulator.chain = cloned.emulator.chain;
  emulator.datumTable = cloned.emulator.datumTable;
  emulator.blockHeight = cloned.emulator.blockHeight;
  emulator.slot = cloned.emulator.slot;
  emulator.time = cloned.emulator.time;
  emulator.treasury = cloned.emulator.treasury;

  const lucidOptions = { slotConfig: cloned.slotConfig };
  const [funderLucid, proverLucid, publisherLucid] = await Promise.all([
    Lucid(emulator, "Custom", lucidOptions),
    Lucid(emulator, "Custom", lucidOptions),
    Lucid(emulator, "Custom", lucidOptions),
  ]);
  funderLucid.selectWallet.fromSeed(cloned.accounts.funder.seedPhrase);
  const proverSigner = resolveProverSigner({
    network,
    walletSeedPhrase: cloned.accounts.prover.seedPhrase,
  });
  proverSigner.selectWallet(proverLucid);
  publisherLucid.selectWallet.fromSeed(cloned.accounts.publisher.seedPhrase);

  return {
    realBlueprint,
    alwaysBlueprint,
    emulator,
    funderAccount: cloned.accounts.funder,
    funderLucid,
    proverLucid,
    proverSigner,
    proverCarriage: {
      lucid: proverLucid,
      address: proverSigner.proofMaterialsAddress,
    },
    nonceUtxo: cloned.nonceUtxo,
    contracts: {
      ...cloned.contracts,
      referenceScriptPublisher: { lucid: publisherLucid },
    },
    catalogue: cloned.catalogue,
    witnessReferenceScripts: cloned.witnessReferenceScripts,
    faultProofReferenceScripts: cloned.faultProofReferenceScripts,
  };
};
