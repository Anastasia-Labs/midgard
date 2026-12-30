import { fileURLToPath } from "node:url";

import {
  buildMidgardRedeemerItemProofTrace,
  cardanoTxBytesToMidgardNativeTxCanonicalCbor,
  computeScriptIntegrityHashForLanguages,
  decodeMidgardNativeTxFullFromCanonicalCbor,
  decodeMidgardVersionedScriptListPreimage,
  encodeMidgardNativeTxCanonical,
  encodeMidgardVersionedScriptListPreimage,
  finalizeMidgardRedeemerItemProof,
  hashMidgardVersionedScript,
  materializeMidgardNativeTxFromCanonical,
  MIDGARD_BOUNDED_ITEM_CHUNK_BYTES,
  MIDGARD_CEK_DATA_TRAVERSE_MAX_SOURCE_SPAN,
  midgardFieldCommitment,
  midgardRedeemerItemDescriptor,
  MidgardRedeemerItemProofModes,
  nextMidgardRedeemerItemProofSpan,
  validateMidgardConsensusTx,
} from "@al-ft/midgard-core";
import {
  applyDoubleCborEncoding,
  CML,
  Data,
  Emulator,
  Lucid,
  type SpendingValidator,
  validatorToAddress,
} from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import { decodeMidgardRedeemers } from "../src/midgard-redeemers.js";
import { countedMachineFieldTrace } from "../src/validation-machine/index.js";
import {
  alwaysSucceedsCompiledCode,
  assertExactFoldSemantics,
  assertExactTerminalSummary,
  cardanoBreadthDataCbor,
  type DataBreadthKind,
  dataNodeCount,
} from "./data-breadth-boundary.assert-exact-fold-semantics.js";
import {
  exactBroadFrontierVector,
  exactTerminalVector,
  maximumRedeemerChunkBytes,
  replayRedeemerItemProof,
} from "./data-breadth-boundary.exact-broad-frontier-vector.js";
import {
  assertSignedBreadthBoundary,
  registerBreadthCorpus,
} from "./helpers/data-breadth-boundary-suite.js";
import {
  buildCollateralFreeMidgardSchemaParallelCandidate,
  buildSignedCardanoSpendRedeemersCandidate,
  CARDANO_BOUNDARY_MAX_TX_SIZE,
  CARDANO_BOUNDARY_TOTAL_COLLATERAL,
  deterministicCardanoBoundaryPrivateKey,
  findSignedCardanoCollectionBoundary,
  measureCollateralizedPlutusFeasibilityCandidate,
  PREPROD_EPOCH_303_BOUNDARY_PARAMETERS,
} from "./helpers/ordered-collection-boundary.js";
import { exerciseMidgardRetainedDaCanonicalBoundary } from "./helpers/retained-da-boundary.js";

if (alwaysSucceedsCompiledCode === undefined) {
  throw new Error(
    "Missing always-succeeds blueprint entry midgard.deposit_spend.else",
  );
}

const spendingScript: SpendingValidator = {
  type: "PlutusV3",
  script: applyDoubleCborEncoding(alwaysSucceedsCompiledCode),
};

const MAXIMUM_REDEEMER_BREADTH_BOUNDARY = {
  constructor: {
    acceptedBreadth: 15_977,
    acceptedDataCborBytes: 15_984,
    acceptedSignedBytes: 16_384,
    adjacentBreadth: 15_978,
    adjacentDataCborBytes: 15_985,
    adjacentSignedBytes: 16_385,
  },
  list: {
    acceptedBreadth: 15_982,
    acceptedDataCborBytes: 15_984,
    acceptedSignedBytes: 16_384,
    adjacentBreadth: 15_983,
    adjacentDataCborBytes: 15_985,
    adjacentSignedBytes: 16_385,
  },
  map: {
    acceptedBreadth: 4_065,
    acceptedDataCborBytes: 15_983,
    acceptedSignedBytes: 16_383,
    adjacentBreadth: 4_066,
    adjacentDataCborBytes: 15_987,
    adjacentSignedBytes: 16_387,
  },
} as const;

export const retainRedeemerBreadth =
  (kinds: readonly DataBreadthKind[]) => async () => {
    const privateKey = deterministicCardanoBoundaryPrivateKey(0);
    const walletAddress = CML.EnterpriseAddress.new(
      0,
      CML.Credential.new_pub_key(privateKey.to_public().hash()),
    )
      .to_address()
      .to_bech32();
    const scriptAddress = validatorToAddress("Custom", spendingScript);
    const genesis = [
      {
        seedPhrase: "",
        privateKey: privateKey.to_bech32(),
        address: walletAddress,
        assets: { lovelace: 1_000_000_000_000n },
      },
      {
        seedPhrase: "",
        privateKey: privateKey.to_bech32(),
        address: walletAddress,
        assets: { lovelace: 1_000_000_000_000n },
      },
      {
        seedPhrase: "",
        privateKey: "",
        address: scriptAddress,
        assets: { lovelace: 10_000_000n },
        outputData: { inline: Data.void() },
      },
    ];
    const seedEmulator = new Emulator(
      genesis,
      PREPROD_EPOCH_303_BOUNDARY_PARAMETERS,
    );
    const walletInputs = (await seedEmulator.getUtxos(walletAddress)).sort(
      (left, right) => left.outputIndex - right.outputIndex,
    );
    const scriptInputs = await seedEmulator.getUtxos(scriptAddress);
    const lucid = await Lucid(seedEmulator, "Custom");
    lucid.selectWallet.fromPrivateKey(privateKey.to_bech32());
    const completedSeed = await lucid
      .newTx()
      .collectFrom([walletInputs[0]!])
      .collectFrom([scriptInputs[0]!], Data.void())
      .pay.ToAddress(walletAddress, { lovelace: 10_000_000n })
      .attach.SpendingValidator(spendingScript)
      .complete({ localUPLCEval: true });
    const signedSeed = await completedSeed.sign.withWallet().complete();
    const seed = measureCollateralizedPlutusFeasibilityCandidate(
      signedSeed.toCBOR(),
    );
    const seedTransaction = CML.Transaction.from_cbor_hex(signedSeed.toCBOR());
    const seedScripts = seedTransaction.witness_set().plutus_v3_scripts();
    expect(seedScripts?.len()).toBe(1);
    const vectors: Record<string, unknown> = {};

    for (const kind of kinds) {
      const buildCandidate = async (breadth: number) => {
        const candidate = await buildSignedCardanoSpendRedeemersCandidate({
          privateKeyBech32: privateKey.to_bech32(),
          feeFundingInput: walletInputs[0]!,
          collateralInput: walletInputs[1]!,
          availableScriptInputs: scriptInputs,
          recipientAddress: walletAddress,
          plutusV3ScriptCborHex: seedScripts!.get(0).to_cbor_hex(),
          redeemerDataCborHex: cardanoBreadthDataCbor(kind, breadth),
          executionMemory: seed.executionMemory,
          executionSteps: seed.executionSteps,
          requestedRedeemerCount: 1,
          minFeeA: PREPROD_EPOCH_303_BOUNDARY_PARAMETERS.minFeeA,
          minFeeB: PREPROD_EPOCH_303_BOUNDARY_PARAMETERS.minFeeB,
          minFeeRefScriptCostPerByte:
            PREPROD_EPOCH_303_BOUNDARY_PARAMETERS.minFeeRefScriptCostPerByte,
          priceMem: PREPROD_EPOCH_303_BOUNDARY_PARAMETERS.priceMem,
          priceStep: PREPROD_EPOCH_303_BOUNDARY_PARAMETERS.priceStep,
          collateralPercentage:
            PREPROD_EPOCH_303_BOUNDARY_PARAMETERS.collateralPercentage,
          costModels: PREPROD_EPOCH_303_BOUNDARY_PARAMETERS.costModels,
        });
        return { ...candidate, requestedItemCount: breadth };
      };
      const boundary = await findSignedCardanoCollectionBoundary({
        maxTxSize: CARDANO_BOUNDARY_MAX_TX_SIZE,
        buildSignedCandidate: buildCandidate,
      });
      const accepted = measureCollateralizedPlutusFeasibilityCandidate(
        boundary.accepted.cborHex,
      );
      const adjacent = measureCollateralizedPlutusFeasibilityCandidate(
        boundary.adjacent.cborHex,
      );
      const { acceptedDataCborHex, adjacentDataCborHex } =
        assertSignedBreadthBoundary(
          kind,
          boundary,
          MAXIMUM_REDEEMER_BREADTH_BOUNDARY[kind],
        );
      expect(accepted.redeemerCount).toBe(1);
      expect(adjacent.redeemerCount).toBe(1);
      expect(accepted.redeemerTags).toEqual([CML.RedeemerTag.Spend]);
      expect(accepted.redeemerIndexes).toEqual([1n]);
      expect(accepted.redeemerDataCborHexes).toEqual([acceptedDataCborHex]);
      expect(adjacent.redeemerDataCborHexes).toEqual([adjacentDataCborHex]);
      expect(accepted.executionMemory).toBe(seed.executionMemory);
      expect(accepted.executionSteps).toBe(seed.executionSteps);
      expect(accepted.totalCollateral).toBe(CARDANO_BOUNDARY_TOTAL_COLLATERAL);
      const acceptedTransaction = CML.Transaction.from_cbor_hex(
        boundary.accepted.cborHex,
      );
      expect(acceptedTransaction.body().withdrawals()).toBeUndefined();
      expect(acceptedTransaction.body().mint()).toBeUndefined();
      const acceptedScripts = acceptedTransaction
        .witness_set()
        .plutus_v3_scripts();
      expect(acceptedScripts?.len()).toBe(1);
      const sourceStoredScriptBytes = Buffer.from(
        acceptedScripts!.get(0).to_raw_bytes(),
      );
      const storedScript = {
        language: "PlutusV3" as const,
        scriptBytes: sourceStoredScriptBytes,
      };
      const sourceScriptHash = hashMidgardVersionedScript(storedScript);
      expect(sourceScriptHash).toBe(acceptedScripts!.get(0).hash().to_hex());

      let collateralRejection:
        | {
            readonly message: string;
            readonly code: string | null;
            readonly detail: string | null;
          }
        | undefined;
      try {
        cardanoTxBytesToMidgardNativeTxCanonicalCbor(
          Buffer.from(boundary.accepted.cborHex, "hex"),
        );
      } catch (error) {
        const structured = error as {
          readonly code?: unknown;
          readonly detail?: unknown;
        };
        collateralRejection = {
          message: error instanceof Error ? error.message : String(error),
          code: typeof structured.code === "string" ? structured.code : null,
          detail:
            typeof structured.detail === "string" ? structured.detail : null,
        };
      }
      expect(collateralRejection).toEqual({
        message:
          "Cardano tx cannot be converted to Midgard native format without dropping fields",
        code: "E_CONVERSION_UNSUPPORTED_FEATURE",
        detail: "collateral_inputs",
      });

      const schemaProjectionSource =
        buildCollateralFreeMidgardSchemaParallelCandidate({
          collateralizedCardanoCborHex: boundary.accepted.cborHex,
          privateKeyBech32: privateKey.to_bech32(),
        });
      const schemaProjectionSourceShape = CML.Transaction.from_cbor_hex(
        schemaProjectionSource.cborHex,
      );
      expect(
        schemaProjectionSourceShape.body().collateral_inputs(),
      ).toBeUndefined();
      expect(
        schemaProjectionSourceShape.body().collateral_return(),
      ).toBeUndefined();
      expect(
        schemaProjectionSourceShape.body().total_collateral(),
      ).toBeUndefined();
      expect(
        Array.from(
          {
            length: schemaProjectionSourceShape.body().inputs().len(),
          },
          (_, index) =>
            schemaProjectionSourceShape
              .body()
              .inputs()
              .get(index)
              .to_cbor_hex(),
        ),
      ).toEqual(
        Array.from(
          {
            length: acceptedTransaction.body().inputs().len(),
          },
          (_, index) =>
            acceptedTransaction.body().inputs().get(index).to_cbor_hex(),
        ),
      );
      expect(
        Array.from(
          {
            length: schemaProjectionSourceShape.body().outputs().len(),
          },
          (_, index) =>
            schemaProjectionSourceShape
              .body()
              .outputs()
              .get(index)
              .to_cbor_hex(),
        ),
      ).toEqual(
        Array.from(
          {
            length: acceptedTransaction.body().outputs().len(),
          },
          (_, index) =>
            acceptedTransaction.body().outputs().get(index).to_cbor_hex(),
        ),
      );
      expect(schemaProjectionSourceShape.body().fee()).toBe(
        acceptedTransaction.body().fee(),
      );
      expect(
        schemaProjectionSourceShape.body().script_data_hash()?.to_hex(),
      ).toBe(acceptedTransaction.body().script_data_hash()?.to_hex());
      const schemaSourceCanonical =
        cardanoTxBytesToMidgardNativeTxCanonicalCbor(
          Buffer.from(schemaProjectionSource.cborHex, "hex"),
        );
      const schemaSourceNative = decodeMidgardNativeTxFullFromCanonicalCbor(
        schemaSourceCanonical,
      );
      const sourceScripts = decodeMidgardVersionedScriptListPreimage(
        schemaSourceNative.witnessSet.scriptTxWitsPreimageCbor,
      );
      expect(sourceScripts).toEqual([
        {
          language: "PlutusV3",
          scriptBytes: sourceStoredScriptBytes,
        },
      ]);
      expect(hashMidgardVersionedScript(sourceScripts[0]!)).toBe(
        hashMidgardVersionedScript({
          language: "PlutusV3",
          scriptBytes: sourceStoredScriptBytes,
        }),
      );
      expect(schemaSourceNative.witnessSet.addrTxWitsPreimageCbor).not.toEqual(
        Buffer.from([0x80]),
      );
      const projectedScriptIntegrityHash =
        computeScriptIntegrityHashForLanguages(
          midgardFieldCommitment(
            schemaSourceNative.witnessSet.redeemerTxWitsPreimageCbor,
          ),
          ["PlutusV3"],
        );
      expect(projectedScriptIntegrityHash).toHaveLength(32);
      expect(storedScript.language).toBe("PlutusV3");
      expect(projectedScriptIntegrityHash).toEqual(
        computeScriptIntegrityHashForLanguages(
          midgardFieldCommitment(
            schemaSourceNative.witnessSet.redeemerTxWitsPreimageCbor,
          ),
          ["PlutusV3"],
        ),
      );

      const schemaProjection = materializeMidgardNativeTxFromCanonical({
        version: schemaSourceNative.version,
        validity: schemaSourceNative.validity,
        body: {
          ...schemaSourceNative.body,
          scriptIntegrityHash: projectedScriptIntegrityHash,
        },
        witnessSet: {
          ...schemaSourceNative.witnessSet,
          addrTxWitsPreimageCbor: Buffer.from([0x80]),
          scriptTxWitsPreimageCbor: encodeMidgardVersionedScriptListPreimage([
            storedScript,
          ]),
        },
      });
      const canonical = encodeMidgardNativeTxCanonical(schemaProjection);
      const native = decodeMidgardNativeTxFullFromCanonicalCbor(canonical);
      expect(native.witnessSet.addrTxWitsPreimageCbor).toEqual(
        Buffer.from([0x80]),
      );
      expect(native.body.scriptIntegrityHash).toEqual(
        projectedScriptIntegrityHash,
      );
      const projectedScripts = decodeMidgardVersionedScriptListPreimage(
        native.witnessSet.scriptTxWitsPreimageCbor,
      );
      expect(projectedScripts).toEqual([storedScript]);
      expect(hashMidgardVersionedScript(projectedScripts[0]!)).toBe(
        sourceScriptHash,
      );
      expect(validateMidgardConsensusTx(native, canonical.length)).toBeNull();
      const redeemers = decodeMidgardRedeemers(
        native.witnessSet.redeemerTxWitsPreimageCbor,
      );
      expect(redeemers).toHaveLength(1);
      expect(redeemers[0]!.dataCborHex).toBe(acceptedDataCborHex);
      expect(redeemers[0]).toMatchObject({
        tag: CML.RedeemerTag.Spend,
        index: 1n,
        exUnits: {
          memory: seed.executionMemory,
          steps: seed.executionSteps,
        },
      });
      const field = countedMachineFieldTrace(
        8,
        native.witnessSet.redeemerTxWitsPreimageCbor,
      );
      expect(field.items).toHaveLength(1);
      const item = field.items[0]!;
      const itemTrace = buildMidgardRedeemerItemProofTrace({
        itemIndex: item.itemIndex,
        itemCount: field.items.length,
        itemBytes: item.bytes,
        mode: MidgardRedeemerItemProofModes.Data,
        expectedPurposeTag: CML.RedeemerTag.Spend,
        expectedPointerIndex: 1,
      });
      expect(itemTrace.steps[0]?.witness.action.kind).toBe("openHeader");
      expect(itemTrace.steps[1]?.witness.action.kind).toBe("openTail");
      const descriptor = midgardRedeemerItemDescriptor(
        itemTrace.steps[1]!.next,
      );
      expect(descriptor).toMatchObject({
        itemIndex: 0,
        itemCount: 1,
        totalLength: item.bytes.length,
        purposeTag: CML.RedeemerTag.Spend,
        pointerIndex: 1,
        dataLength: acceptedDataCborHex.length / 2,
        executionMemory: seed.executionMemory,
        executionSteps: seed.executionSteps,
      });
      expect(descriptor?.itemCommitment).toEqual(item.commitment);
      const dataSteps = replayRedeemerItemProof(itemTrace);
      expect(dataSteps.at(-1)?.action?.kind).toBe("finalizeFrame");
      assertExactFoldSemantics({
        kind,
        breadth: boundary.accepted.requestedItemCount,
        steps: dataSteps,
      });
      const terminalSummary = finalizeMidgardRedeemerItemProof(
        itemTrace.terminal,
      );
      expect(terminalSummary).not.toBeNull();
      assertExactTerminalSummary({
        kind,
        breadth: boundary.accepted.requestedItemCount,
        dataCborHex: acceptedDataCborHex,
        summary: terminalSummary!,
      });
      const maximumItemSourceSpan = itemTrace.steps.reduce(
        (maximum, { control }) =>
          Math.max(
            maximum,
            nextMidgardRedeemerItemProofSpan(control)?.length ?? 0,
          ),
        0,
      );
      expect(maximumItemSourceSpan).toBeLessThanOrEqual(
        MIDGARD_CEK_DATA_TRAVERSE_MAX_SOURCE_SPAN,
      );
      expect(maximumItemSourceSpan).toBeLessThanOrEqual(132);
      expect(maximumRedeemerChunkBytes(itemTrace)).toBeLessThanOrEqual(
        MIDGARD_BOUNDED_ITEM_CHUNK_BYTES,
      );
      const emulator = new Emulator(
        genesis,
        PREPROD_EPOCH_303_BOUNDARY_PARAMETERS,
      );
      const txHash = await emulator.submitTx(boundary.accepted.cborHex);
      await expect(emulator.awaitTx(txHash)).resolves.toBe(true);
      await exerciseMidgardRetainedDaCanonicalBoundary({
        canonicalTransactionCbor: canonical,
        corpusLabel: `maximum-${kind}-redeemer-breadth`,
        sourceScriptHash: hashMidgardVersionedScript({
          language: "PlutusV3",
          scriptBytes: sourceStoredScriptBytes,
        }),
      });

      vectors[`redeemer_${kind}`] = {
        breadth: boundary.accepted.requestedItemCount,
        nodeCount: dataNodeCount(kind, boundary.accepted.requestedItemCount),
        dataCborBytes: acceptedDataCborHex.length / 2,
        signedCardanoBytes: boundary.accepted.signedBytes,
        adjacentBreadth: boundary.adjacent.requestedItemCount,
        adjacentDataCborBytes: adjacentDataCborHex.length / 2,
        adjacentSignedCardanoBytes: boundary.adjacent.signedBytes,
        cardanoCapacityAuthority: {
          signedCardanoBytes: boundary.accepted.signedBytes,
          adjacentSignedCardanoBytes: boundary.adjacent.signedBytes,
          collateralRejection,
        },
        midgardSchemaProjection: {
          sourceShapeBytes: schemaProjectionSource.cborHex.length / 2,
          nativeCanonicalBytes: canonical.length,
          sourceScriptHash: hashMidgardVersionedScript({
            language: "PlutusV3",
            scriptBytes: sourceStoredScriptBytes,
          }),
          canonicalMidgardCredentialScriptHash: sourceScriptHash,
          redeemerFieldBytes:
            native.witnessSet.redeemerTxWitsPreimageCbor.length,
          redeemerItemBytes: item.bytes.length,
          itemProofSteps: itemTrace.steps.length,
          dataTraverseSteps: dataSteps.length,
          maximumSourceSpan: maximumItemSourceSpan,
          maximumChunkBytes: maximumRedeemerChunkBytes(itemTrace),
          broadFrontier: exactBroadFrontierVector(kind, dataSteps),
          terminal: exactTerminalVector(dataSteps),
        },
        collateralRejection,
      };
    }

    expect(Object.keys(vectors)).toEqual(
      kinds.map((kind) => `redeemer_${kind}`),
    );
  };

// The other redeemer files import this case. Only the original entry point
// owns the map case and the single-file retained-DA corpus run.
if (expect.getState().testPath === fileURLToPath(import.meta.url)) {
  if (process.env.MIDGARD_BOUNDARY_CORPUS_JSONL !== undefined) {
    registerBreadthCorpus(retainRedeemerBreadth);
  } else {
    describe("canonical V1 Cardano Data breadth boundaries", () => {
      it(
        "retains maximum map breadth through genuine Cardano redeemers and the Midgard schema projection",
        retainRedeemerBreadth(["map"]),
        600_000,
      );
    });
  }
}
