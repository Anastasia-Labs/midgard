import fs from "node:fs";

import {
  buildNativeSignedSplit,
  decodeCoin,
  outputHasMultiAssets,
} from "./native-tx-workload-utils.mjs";
import { deriveCalibratedClientCapacity } from "./throughput-benchmark-utils.mjs";
import { runNoOpCalibrationStage } from "./throughput-valid-stress.calibration.mjs";
import {
  makeChainCursors,
  prebuildChain,
} from "./throughput-valid-stress.create-runtime-sampler.mjs";
import { estimateRequiredCorpusRows } from "./throughput-valid-stress.evaluate-stage.mjs";
import {
  fetchTxStatus,
  fetchUtxos,
  rebuildHttpClient,
  submitTxHex,
  waitForAcceptedTx,
} from "./throughput-valid-stress.node-client.mjs";
import { writeEngineEvent } from "./throughput-valid-stress.run-records.mjs";
import {
  benchmarkMode,
  chainLength,
  corpusIndexPath,
  corpusManifestPath,
  corpusPath,
  corpusReadAheadRows,
  corpusShape,
  corpusSliceId,
  envValue,
  fanoutEnabled,
  fanoutMaxOutputsPerTx,
  fanoutOutputLovelace,
  httpConnectionsSetting,
  httpPipelining,
  maxChains,
  minLovelace,
  noOpCalibrationPath,
  openLoopRate,
  rampMaxTps,
  requireFreshChains,
  requireNoOpCalibration,
  setMaxChains,
  setSubmitConcurrency,
  submitConcurrencySetting,
  targetAcceptedTps,
  utxosPerWallet,
} from "./throughput-valid-stress.settings.mjs";
import {
  corpusRowsForEntries,
  loadCorpusIndex,
  loadCorpusManifest,
  selectCorpusIndexEntries,
  validateCorpusSlice,
  verifyCorpusArtifactIdentity,
} from "./throughput-valid-stress-corpus.mjs";

/**
 * Estimates a safe leaf value for generated fanout UTxOs.
 */
const defaultFanoutOutputLovelace = (minFeeA, minFeeB) => {
  const estimatedTxBytes = 900n;
  const estimatedFee = minFeeA * estimatedTxBytes + minFeeB;
  return estimatedFee * BigInt(chainLength + 2) + 1_000_000n;
};

/**
 * Expands available source UTxOs into enough independent benchmark chains.
 */
const ensureFanoutCandidates = async ({ candidates, minFeeA, minFeeB }) => {
  if (!fanoutEnabled || maxChains === null || candidates.length >= maxChains) {
    return {
      candidates,
      fanoutTxCount: 0,
      fanoutOutputCount: 0,
    };
  }

  const leafLovelace =
    fanoutOutputLovelace ?? defaultFanoutOutputLovelace(minFeeA, minFeeB);
  const result = [...candidates];
  let fanoutTxCount = 0;
  let fanoutOutputCount = 0;

  result.sort((a, b) =>
    a.lovelace === b.lovelace ? 0 : a.lovelace > b.lovelace ? -1 : 1,
  );

  for (
    let sourceIndex = 0;
    result.length < maxChains && sourceIndex < result.length;
    sourceIndex += 1
  ) {
    const source = result[sourceIndex];
    if (outputHasMultiAssets(source.outputCbor)) {
      continue;
    }

    const remainingAfterSpendingSource = result.length - 1;
    const neededOutputs = maxChains - remainingAfterSpendingSource;
    const affordableOutputs = Number(source.lovelace / leafLovelace);
    const outputCount = Math.min(
      fanoutMaxOutputsPerTx,
      neededOutputs,
      affordableOutputs,
    );
    if (outputCount <= 1) {
      continue;
    }

    const split = buildNativeSignedSplit({
      spendOutRefCbor: source.spendOutRefCbor,
      inputOutputCbor: source.outputCbor,
      signer: source.signer,
      outputCount,
      minFeeA,
      minFeeB,
    });
    const txIdHex = split.txId.toString("hex");
    const submittedResult = await submitTxHex(split.txHex);
    if (!submittedResult.ok) {
      throw new Error(
        `fanout submit failed for ${source.outRefHex}: status=${submittedResult.status} body=${submittedResult.body ?? ""}`,
      );
    }
    const status = await waitForAcceptedTx(txIdHex, "fanout tx");
    console.log(
      `fanout tx accepted: tx=${txIdHex} status=${status} outputs=${split.outputs.length} source=${source.outRefHex}`,
    );

    result.splice(
      sourceIndex,
      1,
      ...split.outputs.map((output) => ({
        walletKey: source.walletKey,
        address: source.address,
        signer: source.signer,
        spendOutRefCbor: output.spendOutRefCbor,
        outputCbor: output.outputCbor,
        lovelace: decodeCoin(output.outputCbor),
        outRefHex: output.outRefHex,
      })),
    );
    fanoutTxCount += 1;
    fanoutOutputCount += split.outputs.length;
    sourceIndex += split.outputs.length - 1;
  }

  return {
    candidates: result,
    fanoutTxCount,
    fanoutOutputCount,
  };
};

/**
 * Picks the chains the run submits, from the corpus slice (with its no-op
 * calibration) or from the wallets' own UTxOs, and opens cursors over them.
 */
export const prepareWorkload = async ({
  usingCorpus,
  wallets,
  minFeeA,
  minFeeB,
  configForReport,
  openCorpusReader,
  setPhase,
}) => {
  /** @type {any[]} */
  let candidates = [];
  let fanout = {
    candidates: [],
    fanoutTxCount: 0,
    fanoutOutputCount: 0,
  };
  let effectiveCandidates = [];
  /** @type {{ outRefHex: string; txs: any; signer?: any; outputCbor?: Buffer; spendOutRefCbor?: Buffer; walletKey?: string; address?: string; lovelace?: bigint; }[]} */
  let selectedChains = [];
  let uniquePrebuiltTxIdCount = 0;
  let replaySkipped = 0;
  let duplicateSkipped = 0;
  let chainBuildSkipped = 0;
  let cursors;
  let corpusManifest = null;
  let corpusArtifactIdentity = null;
  let corpusIndexEntries = [];
  let corpusValidation = null;
  let noOpCalibration = { enabled: false, required: requireNoOpCalibration };

  if (usingCorpus) {
    if (corpusIndexPath === null || corpusManifestPath === null) {
      throw new Error(
        "STRESS_CORPUS_PATH requires corpus index and manifest paths",
      );
    }
    if (corpusSliceId === null || String(corpusSliceId).trim().length === 0) {
      throw new Error("STRESS_CORPUS_SLICE_ID is required in corpus mode");
    }
    setPhase("corpus-preflight");
    corpusManifest = await loadCorpusManifest(corpusManifestPath);
    const fullIndex = await loadCorpusIndex(corpusIndexPath);
    if (
      maxChains === null &&
      Number.isSafeInteger(corpusManifest.chainCount) &&
      corpusManifest.chainCount > 0
    ) {
      setMaxChains(corpusManifest.chainCount);
    }
    corpusIndexEntries = selectCorpusIndexEntries({
      index: fullIndex,
      corpusSliceId,
      corpusShape,
      maxChains,
    });
    corpusArtifactIdentity = await verifyCorpusArtifactIdentity({
      corpusPath,
      indexPath: corpusIndexPath,
      manifestPath: corpusManifestPath,
      manifest: corpusManifest,
    });
    corpusValidation = await validateCorpusSlice({
      corpusPath,
      indexEntries: corpusIndexEntries,
    });
    configForReport.corpus.artifactIdentity = corpusArtifactIdentity;
    const availableRows = corpusRowsForEntries(corpusIndexEntries);
    const requiredRows = estimateRequiredCorpusRows();
    if (availableRows < requiredRows) {
      throw new Error(
        `corpus_exhausted_preflight: selected slice has ${availableRows} rows, estimated worst-case need is ${requiredRows}`,
      );
    }
    uniquePrebuiltTxIdCount = corpusValidation.uniqueTxHashes;
    selectedChains = corpusIndexEntries.map((entry) => ({
      outRefHex: entry.chainId,
      txs: { length: entry.rowCount },
    }));
    effectiveCandidates = selectedChains;
    fanout = {
      candidates: effectiveCandidates,
      fanoutTxCount: 0,
      fanoutOutputCount: 0,
    };
    console.log(
      `Using corpus slice ${corpusSliceId} with ${corpusIndexEntries.length} chains and ${availableRows} rows`,
    );

    setPhase("noop-calibration");
    const calibrationSliceId = envValue(
      "STRESS_CALIBRATION_CORPUS_SLICE_ID",
      corpusSliceId,
    );
    let calibrationEntries = corpusIndexEntries;
    if (calibrationSliceId !== corpusSliceId) {
      calibrationEntries = selectCorpusIndexEntries({
        index: fullIndex,
        corpusSliceId: calibrationSliceId,
        corpusShape,
        maxChains,
      });
    }
    noOpCalibration = await runNoOpCalibrationStage({
      cursors: openCorpusReader({
        corpusPath,
        indexEntries: calibrationEntries,
        // Calibration touches every chain round-robin. Keeping the measured
        // reader's 50-row buffer here would retain 204,800 parsed rows for
        // the formal 4,096-chain corpus before any node traffic begins.
        readAheadRows: 1,
      }),
      targetRateTps:
        benchmarkMode === "open"
          ? openLoopRate
          : benchmarkMode === "closed"
            ? targetAcceptedTps
            : rampMaxTps,
    });
    if ("maxObservedInFlight" in noOpCalibration) {
      const calibratedCapacity = deriveCalibratedClientCapacity({
        observedMaxInFlight: noOpCalibration.maxObservedInFlight,
        targetRateTps:
          benchmarkMode === "open"
            ? openLoopRate
            : benchmarkMode === "closed"
              ? targetAcceptedTps
              : rampMaxTps,
        assumedAcceptanceLatencyMs: corpusManifest.assumedAcceptanceLatencyMs,
        activeChainCount: corpusIndexEntries.length,
        httpPipelining,
      });
      noOpCalibration.effectiveClientCapacity = calibratedCapacity;
      configForReport.calibration.effectiveClientCapacity = calibratedCapacity;
      fs.writeFileSync(
        noOpCalibrationPath,
        `${JSON.stringify(noOpCalibration, null, 2)}\n`,
      );
      writeEngineEvent("calibration_capacity_selected", {
        effectiveClientCapacity: calibratedCapacity,
      });
      if (submitConcurrencySetting.sentinel) {
        setSubmitConcurrency(calibratedCapacity.submitConcurrency);
      }
      if (httpConnectionsSetting.sentinel) {
        await rebuildHttpClient({
          connections: calibratedCapacity.httpConnections,
        });
      }
    }
    cursors = openCorpusReader({
      corpusPath,
      indexEntries: corpusIndexEntries,
      readAheadRows: corpusReadAheadRows,
    });
  } else {
    const seenOutRefs = new Set();
    for (const wallet of wallets) {
      const utxos = await fetchUtxos(wallet.address);
      let selected = 0;
      for (const utxo of utxos) {
        if (selected >= utxosPerWallet) {
          break;
        }
        const outRefHex = utxo.outref.toLowerCase();
        if (seenOutRefs.has(outRefHex)) {
          continue;
        }
        try {
          const coin = decodeCoin(utxo.outputCbor);
          if (coin < minLovelace) {
            continue;
          }
          candidates.push({
            walletKey: wallet.key,
            address: wallet.address,
            signer: wallet.signer,
            spendOutRefCbor: Buffer.from(utxo.outref, "hex"),
            outputCbor: Buffer.from(utxo.outputCbor, "hex"),
            lovelace: coin,
            outRefHex,
          });
          seenOutRefs.add(outRefHex);
          selected += 1;
        } catch {
          // Skip malformed or non-decodable UTxOs.
        }
      }
      console.log(
        `wallet ${wallet.key} address=${wallet.address} selected_utxos=${selected}`,
      );
    }

    if (candidates.length === 0) {
      throw new Error("No spendable UTxOs found for configured wallets");
    }

    setPhase("fanout");
    fanout = await ensureFanoutCandidates({
      candidates,
      minFeeA,
      minFeeB,
    });
    effectiveCandidates = fanout.candidates;
    console.log(
      `Available benchmark source UTxOs after fanout: ${effectiveCandidates.length} (fanout_txs=${fanout.fanoutTxCount}, fanout_outputs=${fanout.fanoutOutputCount})`,
    );

    setPhase("prebuild");
    const generatedTxIds = new Set();
    for (const candidate of effectiveCandidates) {
      if (maxChains !== null && selectedChains.length >= maxChains) {
        break;
      }
      let txs;
      try {
        txs = prebuildChain(candidate, chainLength, { minFeeA, minFeeB });
      } catch (error) {
        chainBuildSkipped += 1;
        console.log(
          `Skipping source UTxO that cannot fund requested chain: outref=${candidate.outRefHex} lovelace=${candidate.lovelace.toString()} reason=${error instanceof Error ? error.message : String(error)}`,
        );
        continue;
      }
      if (txs.length === 0) {
        continue;
      }
      if (requireFreshChains) {
        const firstStatus = await fetchTxStatus(txs[0].txIdHex);
        if (firstStatus !== "not_found") {
          replaySkipped += 1;
          continue;
        }
      }
      let hasDuplicate = false;
      for (const tx of txs) {
        if (generatedTxIds.has(tx.txIdHex)) {
          hasDuplicate = true;
          break;
        }
      }
      if (hasDuplicate) {
        duplicateSkipped += 1;
        continue;
      }
      for (const tx of txs) {
        generatedTxIds.add(tx.txIdHex);
      }
      selectedChains.push({
        ...candidate,
        txs,
      });
    }
    uniquePrebuiltTxIdCount = generatedTxIds.size;

    if (selectedChains.length === 0) {
      throw new Error(
        "No eligible fresh chains found. Increase STRESS_UTXOS_PER_WALLET or disable STRESS_REQUIRE_FRESH_CHAINS=false for diagnostics.",
      );
    }

    console.log(
      `Using ${selectedChains.length} independent prebuilt chains (replay_skipped=${replaySkipped}, duplicate_skipped=${duplicateSkipped}, chain_build_skipped=${chainBuildSkipped})`,
    );

    cursors = makeChainCursors(selectedChains);
  }
  return {
    candidates,
    fanout,
    effectiveCandidates,
    selectedChains,
    uniquePrebuiltTxIdCount,
    replaySkipped,
    duplicateSkipped,
    chainBuildSkipped,
    cursors,
    corpusManifest,
    corpusArtifactIdentity,
    corpusValidation,
    noOpCalibration,
  };
};
