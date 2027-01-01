/**
 * Run-shared snapshot of the default validation-trace defense scene
 * (`setUpScene()` + `publishExpiryReferences()`), built once per Vitest run
 * and cloned per scenario so the interactive-emulator suites do not redeploy
 * the full validation-trace dispute chain on every test.
 */
import { canonicalBlockEvidenceFromVerifiedPayload } from "@al-ft/midgard-fault-proofs/evidence";
import { resolveProverSigner } from "@al-ft/midgard-fault-proofs/runtime";
import { authenticatedHeaderObservation } from "@al-ft/midgard-fault-proofs/test-support/canonical-block-evidence-fixture";
import { recordCrossBlockRawEmulator } from "@al-ft/midgard-fault-proofs/test-support/cross-block-raw-emulator";
import { singleLedgerAt } from "@al-ft/midgard-fault-proofs/test-support/predecessor-ledger";
import {
  type Block,
  type ExpiryReferences,
  network,
  publishExpiryReferences,
  type Scene,
  setUpScene,
} from "@al-ft/midgard-fault-proofs/test-support/validation-trace-defender-scene";
import { admitCompleteCanonicalReplayPredecessor } from "@al-ft/midgard-fault-proofs/workflow/complete-replay";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { loadOrCreateRunSharedFixture } from "@al-ft/midgard-test-support/run-shared-fixtures";
import {
  Emulator,
  generateEmulatorAccount,
  Lucid,
} from "@lucid-evolution/lucid";

import { type EmulatorState, emulatorState } from "./emulator-snapshot.js";

const PROVER_GENESIS_TX_HASH = "ee".repeat(32);
const PROVER_FUNDING_LOVELACE = 60_000_000_000n;

type SerializedDefenseScene = {
  readonly emulatorState: EmulatorState;
  readonly slotZeroTimeMs: number;
  readonly realBlueprint: Scene["h"]["realBlueprint"];
  readonly alwaysBlueprint: Scene["h"]["alwaysBlueprint"];
  readonly funderAccount: Scene["h"]["funderAccount"];
  readonly nonceUtxo: Scene["h"]["nonceUtxo"];
  readonly contracts: Omit<Scene["h"]["contracts"], "referenceScriptPublisher">;
  readonly publisherAddress: string;
  readonly catalogue: Scene["h"]["catalogue"];
  readonly witnessReferenceScripts: Scene["h"]["witnessReferenceScripts"];
  readonly faultProofReferenceScripts: Scene["h"]["faultProofReferenceScripts"];
  readonly chain: Scene["chain"];
  readonly hubOracle: Scene["hubOracle"];
  readonly caseConfig: Scene["caseConfig"];
  readonly protocolParams: Scene["protocolParams"];
  readonly references: Scene["references"];
  readonly expiry: ExpiryReferences;
  readonly failing: Scene["failing"];
  readonly passing: Scene["passing"];
  readonly forced: Scene["forced"];
  readonly operator: Scene["operator"];
  readonly funder: Scene["funder"];
};

const buildDefaultDefenseSceneSnapshot =
  async (): Promise<SerializedDefenseScene> => {
    const scene = await setUpScene();
    const expiry = await publishExpiryReferences(scene);
    const publisherAddress =
      await scene.h.contracts.referenceScriptPublisher.lucid.wallet().address();
    const { referenceScriptPublisher: _publisher, ...serializableContracts } =
      scene.h.contracts;
    const { emulator } = scene.h;
    return {
      emulatorState: emulatorState(emulator),
      slotZeroTimeMs: emulator.now() - emulator.slot * 1_000,
      realBlueprint: scene.h.realBlueprint,
      alwaysBlueprint: scene.h.alwaysBlueprint,
      funderAccount: structuredClone(scene.h.funderAccount),
      nonceUtxo: structuredClone(scene.h.nonceUtxo),
      contracts: structuredClone(serializableContracts),
      publisherAddress,
      catalogue: structuredClone(scene.h.catalogue),
      witnessReferenceScripts: structuredClone(scene.h.witnessReferenceScripts),
      faultProofReferenceScripts: structuredClone(
        scene.h.faultProofReferenceScripts,
      ),
      chain: structuredClone(scene.chain),
      hubOracle: structuredClone(scene.hubOracle),
      caseConfig: structuredClone(scene.caseConfig),
      protocolParams: structuredClone(scene.protocolParams),
      references: structuredClone(scene.references),
      expiry: structuredClone(expiry),
      failing: structuredClone(scene.failing),
      passing: structuredClone(scene.passing),
      forced: structuredClone(scene.forced),
      operator: structuredClone(scene.operator),
      funder: structuredClone(scene.funder),
    };
  };

let cachedSnapshotPromise: Promise<SerializedDefenseScene> | undefined;

const getDefaultDefenseSceneSnapshot = (): Promise<SerializedDefenseScene> => {
  cachedSnapshotPromise ??= loadOrCreateRunSharedFixture(
    "validation-trace-defense-scene-interactive-default",
    async () => ({
      shared: await buildDefaultDefenseSceneSnapshot(),
      created: undefined,
    }),
  ).then(({ shared }) => shared);
  return cachedSnapshotPromise;
};

const toBuffer = (bytes: Uint8Array): Buffer =>
  Buffer.isBuffer(bytes)
    ? bytes
    : Buffer.from(bytes.buffer, bytes.byteOffset, bytes.byteLength);

const restoreBuffers = <T>(value: T): T => {
  if (value instanceof Uint8Array) {
    return toBuffer(value) as unknown as T;
  }
  if (Array.isArray(value)) {
    return value.map((item) => restoreBuffers(item)) as unknown as T;
  }
  if (value instanceof Map) {
    return new Map(
      [...value.entries()].map(([k, v]) => [
        restoreBuffers(k),
        restoreBuffers(v),
      ]),
    ) as unknown as T;
  }
  if (value instanceof Set) {
    return new Set(
      [...value].map((item) => restoreBuffers(item)),
    ) as unknown as T;
  }
  if (typeof value === "object" && value !== null) {
    const prototype = Object.getPrototypeOf(value) as unknown;
    if (prototype === Object.prototype || prototype === null) {
      const out: Record<string, unknown> = {};
      for (const [k, v] of Object.entries(value)) {
        out[k] = restoreBuffers(v);
      }
      return out as T;
    }
  }
  return value;
};

const restoreBlock = async (raw: Block): Promise<Block> => {
  const cloned = restoreBuffers(structuredClone(raw));
  const payloadEnvelopeCbor = toBuffer(cloned.payloadEnvelopeCbor);
  const evidence = await canonicalBlockEvidenceFromVerifiedPayload({
    observation: authenticatedHeaderObservation({
      header: cloned.evidence.header,
      headerHash: cloned.evidence.headerHash,
    }),
    payloadEnvelopeCbor,
    daProvenance: cloned.evidence.provenance.da,
  });
  const predecessor = await admitCompleteCanonicalReplayPredecessor({
    currentEvidence: evidence,
    ledgerAt: singleLedgerAt(
      evidence.header.prevHeaderHash,
      cloned.predecessorEntries,
      evidence.header.prevUtxosRoot,
    ),
  });
  return {
    ...cloned,
    payloadEnvelopeCbor,
    view: await SDKDa.decodeDaBlockView(payloadEnvelopeCbor),
    evidence,
    context: { predecessor },
  };
};

/**
 * Restores an isolated copy of the default validation-trace defense scene and
 * its published expiry references. A fresh funded prover wallet is injected
 * into the cloned emulator ledger; the reference-script publisher is restored
 * read-only (callers passing `beforeFollow` to publish authenticated scripts
 * build a fresh scene instead).
 */
export const restoreDefaultDefenseScene = async (): Promise<{
  readonly scene: Scene;
  readonly expiry: ExpiryReferences;
}> => {
  const snapshot = await getDefaultDefenseSceneSnapshot();
  const state = structuredClone(snapshot.emulatorState);
  const emulator = new Emulator(
    [],
    state.protocolParameters as Emulator["protocolParameters"],
    state.treasury as Emulator["treasury"],
  );
  Object.assign(emulator, state);

  // Give the restored scene its own funded prover account and signer.
  const proverAccount = generateEmulatorAccount({
    lovelace: PROVER_FUNDING_LOVELACE,
  });
  const proverSigner = resolveProverSigner({
    network,
    walletSeedPhrase: proverAccount.seedPhrase,
  });
  emulator.ledger[`${PROVER_GENESIS_TX_HASH}0`] = {
    spent: false,
    utxo: {
      txHash: PROVER_GENESIS_TX_HASH,
      outputIndex: 0,
      address: proverSigner.address,
      assets: { lovelace: PROVER_FUNDING_LOVELACE },
    },
  };

  const slotConfig = {
    zeroTime: snapshot.slotZeroTimeMs,
    zeroSlot: 0,
    slotLength: 1_000,
  };
  const funderLucid = await Lucid(emulator, "Custom", { slotConfig });
  funderLucid.selectWallet.fromSeed(snapshot.funder.seedPhrase);

  const proverLucid = await Lucid(emulator, "Custom", { slotConfig });
  proverSigner.selectWallet(proverLucid);

  const publisherLucid = await Lucid(emulator, "Custom", { slotConfig });
  publisherLucid.selectWallet.fromAddress(snapshot.publisherAddress, []);

  const contracts: Scene["h"]["contracts"] = {
    ...structuredClone(snapshot.contracts),
    referenceScriptPublisher: { lucid: publisherLucid },
  };
  const h: Scene["h"] = {
    realBlueprint: snapshot.realBlueprint,
    alwaysBlueprint: snapshot.alwaysBlueprint,
    emulator,
    funderAccount: structuredClone(snapshot.funderAccount),
    funderLucid,
    proverLucid,
    proverSigner,
    proverCarriage: {
      lucid: proverLucid,
      address: proverSigner.proofMaterialsAddress,
    },
    nonceUtxo: structuredClone(snapshot.nonceUtxo),
    contracts,
    catalogue: structuredClone(snapshot.catalogue),
    witnessReferenceScripts: structuredClone(snapshot.witnessReferenceScripts),
    faultProofReferenceScripts: structuredClone(
      snapshot.faultProofReferenceScripts,
    ),
  };
  const [failing, passing, forced] = await Promise.all([
    restoreBlock(snapshot.failing),
    restoreBlock(snapshot.passing),
    restoreBlock(snapshot.forced),
  ]);
  const scene: Scene = {
    l1: recordCrossBlockRawEmulator({ emulator }),
    h,
    chain: structuredClone(snapshot.chain),
    hubOracle: structuredClone(snapshot.hubOracle),
    caseConfig: structuredClone(snapshot.caseConfig),
    protocolParams: structuredClone(snapshot.protocolParams),
    references: structuredClone(snapshot.references),
    failing,
    passing,
    forced,
    operator: structuredClone(snapshot.operator),
    funder: structuredClone(snapshot.funder),
  };
  return {
    scene,
    expiry: structuredClone(snapshot.expiry),
  };
};
