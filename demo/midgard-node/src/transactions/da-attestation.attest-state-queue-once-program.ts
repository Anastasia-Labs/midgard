import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { Effect, Option } from "effect";

import { DaPayloadsDB } from "../database/index.js";
import { DatabaseError } from "../database/utils/common.js";
import { NodeConfig } from "../services/config.make-config.js";
import { Database } from "../services/database.js";
import { type IntentJournal, openPlan } from "../services/intent-journal.js";
import { Lucid } from "../services/lucid.js";
import {
  availabilityParametersFromExplicitEnvironment,
  availabilityParametersFromManifest,
} from "../services/midgard-contracts.load-reference-script-auth-validator.js";
import {
  ContractDeploymentIdentity,
  MidgardContracts,
} from "../services/midgard-contracts.make-midgard-contract-runtime.js";
import { attestHeader } from "./da-attestation.attest-header.js";
import {
  type AttestStateQueueHeaderResult,
  type AttestStateQueueOnceOptions,
  fetchDaAttestationReferenceScripts,
  fetchDaParamsUtxo,
} from "./da-attestation.fetch-da-attestation-reference-scripts.js";
import {
  DA_ATTESTATION_POOL_SKIP_EVENT,
  daBondPoolBackingAttestationProgram,
  fetchUnattestedHeaders,
  isDaBondPoolAttestationSkip,
} from "./da-attestation.fetch-unattested-headers.js";
import {
  TxConfirmError,
  TxSignError,
  TxSubmitError,
} from "./utils.await-required-output-visibility.js";
import { TxExpiredError } from "./utils.tx-expiry.js";

export const attestStateQueueOnceProgram = (
  options: AttestStateQueueOnceOptions = {},
): Effect.Effect<
  readonly AttestStateQueueHeaderResult[],
  | SDK.DataCoercionError
  | SDK.HashingError
  | SDK.LinkedListError
  | SDK.LucidError
  | SDKDa.DaAttestationBuildError
  | SDKStateQueue.StateQueueError
  | DatabaseError
  | TxConfirmError
  | TxExpiredError
  | TxSignError
  | TxSubmitError,
  | Lucid
  | MidgardContracts
  | NodeConfig
  | Database
  | ContractDeploymentIdentity
  | IntentJournal
> =>
  Effect.gen(function* () {
    const lucidService = yield* Lucid;
    const contracts = yield* MidgardContracts;
    const nodeConfig = yield* NodeConfig;
    const deploymentIdentity = yield* ContractDeploymentIdentity;
    // One plan for the round, opened before its first L1 read.
    const plan = yield* openPlan;
    yield* lucidService.switchToOperatorsMainWallet;
    const lucid = lucidService.api;
    const daParams = yield* fetchDaParamsUtxo(lucid, contracts);
    const availabilityParameters =
      deploymentIdentity.manifest === undefined
        ? availabilityParametersFromExplicitEnvironment()
        : availabilityParametersFromManifest(
            deploymentIdentity.manifest.availabilityChallenge,
          );
    const referenceScripts = yield* fetchDaAttestationReferenceScripts(
      lucid,
      lucidService.referenceScriptsAddress,
      contracts,
    );
    const targets = yield* fetchUnattestedHeaders(
      contracts,
      options.headerHash,
    );
    yield* Effect.logInfo(
      `DA attestation targets selected: count=${targets.length.toString()},headers=${targets.map((target) => target.headerHash).join(",")}`,
    );
    const results: AttestStateQueueHeaderResult[] = [];
    for (const target of targets) {
      const payloadRow = yield* DaPayloadsDB.retrieveByHeaderHash(
        Buffer.from(target.headerHash, "hex"),
      );
      if (Option.isNone(payloadRow)) {
        return yield* Effect.fail(
          new SDKStateQueue.StateQueueError({
            message:
              "Refusing to attest a state-queue header without its canonical retained DA payload",
            cause: `header=${target.headerHash}`,
          }),
        );
      }
      const payloadCbor = payloadRow.value[DaPayloadsDB.Columns.PAYLOAD_CBOR];
      const availabilityCommitment = SDKDa.buildDaAvailabilityCommitment({
        deploymentIdentity: contracts.hubOracle.policyId,
        headerHash: target.headerHash,
        payload: payloadCbor,
        responseGeometry: availabilityParameters.response_geometry,
      });
      const outcome = yield* Effect.either(
        daBondPoolBackingAttestationProgram(
          lucid,
          contracts,
          availabilityParameters,
        ).pipe(
          Effect.zipRight(
            attestHeader({
              lucid,
              contracts,
              nodeConfig,
              daParamsUtxo: daParams.utxo,
              daParamsDatum: daParams.datum,
              target,
              referenceScripts,
              availabilityCommitment,
              availabilityParameters,
              plan,
            }),
          ),
        ),
      );
      if (outcome._tag === "Right") {
        results.push(outcome.right);
        continue;
      }
      if (!isDaBondPoolAttestationSkip(outcome.left)) {
        return yield* Effect.fail(outcome.left);
      }
      // A short or Withdrawing pool never fails the attestation
      // loop. The pool backs every header alike, so the rest of the round is
      // skipped too; the next round retries once the pool is topped up or its
      // withdrawal is cancelled.
      yield* Effect.logWarning(
        `DA attestation skipped for this round at header ${target.headerHash}: ${outcome.left.message} (reason=${outcome.left.reason}, ${String(outcome.left.cause)}). Top up the DA bond pool or cancel its withdrawal; the next round retries.`,
      ).pipe(
        Effect.annotateLogs({
          event: DA_ATTESTATION_POOL_SKIP_EVENT,
          reason: outcome.left.reason,
          headerHash: target.headerHash,
          remainingTargets: String(targets.length - results.length - 1),
        }),
      );
      break;
    }
    return results;
  });
