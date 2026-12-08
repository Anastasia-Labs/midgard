import {
  type BuildTxWithRedeemer,
  calculateMinLovelaceFromUTxO,
  credentialToAddress,
  Data,
  LucidEvolution,
  scriptHashToCredential,
  toUnit,
  TxBuilder,
  UTxO,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  ACTIVE_OPERATORS_ROOT_ASSET_NAME,
  ActiveOperatorMintRedeemer,
} from "./active-operators.js";
import { DA_AVAILABILITY_PROFILE_BOND_AMOUNTS } from "./availability-challenge.js";
import { scriptRewardAddress } from "./cardano-addresses.js";
import {
  Bech32DeserializationError,
  MidgardValidators,
  UnspecifiedNetworkError,
} from "./common.js";
import {
  CORRECTION_LOCK_ASSET_NAME,
  CorrectionLockDatum,
} from "./correction-lock.js";
import {
  DaParamsDatum,
  type DaParamsDatum as DaParamsDatumType,
  daParamsUnit,
} from "./da-attestation.js";
import { appendDaBondPoolInitialization } from "./da-bond-pool-transactions.js";
import {
  FRAUD_PROOF_CATALOGUE_ASSET_NAME,
  FraudProofCatalogueDatum,
  FraudProofCatalogueMintRedeemer,
} from "./fraud-proof/catalogue.js";
import { appendValidationCaseConfigInitialization } from "./fraud-proof/validation-case.config-initialization.js";
import {
  HUB_ORACLE_ASSET_NAME,
  HubOracleDatum,
  makeHubOracleDatum,
} from "./hub-oracle.js";
import {
  castConfirmedStateToData,
  makeGenesisConfirmedState,
} from "./ledger-state.js";
import { encodeLinkedListNodeView, LinkedListNodeView } from "./linked-list.js";
import {
  REGISTERED_OPERATORS_ROOT_ASSET_NAME,
  RegisteredOperatorMintRedeemer,
} from "./registered-operators.js";
import {
  RETIRED_OPERATORS_ROOT_ASSET_NAME,
  RetiredOperatorMintRedeemer,
} from "./retired-operators.js";
import {
  INITIAL_SCHEDULER_DATUM,
  SCHEDULER_ASSET_NAME,
  SchedulerDatum,
  SchedulerMintRedeemer,
} from "./scheduler.js";
import {
  STATE_QUEUE_NODE_MIN_LOVELACE,
  STATE_QUEUE_ROOT_ASSET_NAME,
  StateQueueRedeemer,
} from "./state-queue.js";
import { requireUniqueOutputIndex } from "./tx-context-redeemer.js";
import { appendEventHistoryInitialization } from "./user-events/history-initialization.js";

export type AtomicProtocolInitReferenceScripts = {
  readonly depositHistory: UTxO;
  readonly withdrawalHistory: UTxO;
  readonly hubOracleMinting: UTxO;
  /** Committee-only; omitted when `midgardValidators.daScheme === "celestia-v1"`. */
  readonly daParamsGovernorMinting?: UTxO;
  readonly schedulerMinting: UTxO;
  readonly stateQueueMinting: UTxO;
  readonly registeredOperatorsMinting: UTxO;
  readonly activeOperatorsMinting: UTxO;
  readonly retiredOperatorsMinting: UTxO;
  readonly fraudProofCatalogueMinting: UTxO;
  /** Committee-only; omitted when `midgardValidators.daScheme === "celestia-v1"`. */
  readonly daBondPoolMinting?: UTxO;
  readonly validationCaseConfigMinting: UTxO;
};

export type InitializationParams = {
  midgardValidators: MidgardValidators;
  fraudProofCatalogueMerkleRoot: string;
  /** Committee-only; omitted when `midgardValidators.daScheme === "celestia-v1"`. */
  daParams?: DaParamsDatumType;
  oneShotNonceUTxO: UTxO;
  validityRange: {
    readonly validFrom: bigint;
    readonly validTo: bigint;
  };
  /**
   * The published minting scripts init reads. Fault-proof and protocol scripts
   * deploy as reference scripts and are never attached inline.
   */
  referenceScripts: AtomicProtocolInitReferenceScripts;
  /**
   * The DA bond pool's initial lovelace, at least the pool floor. Defaults to
   * the floor plus one bond (`da_bond_pool_floor_lovelace +
   * da_bond_lovelace` of the selected deployment profile, which the pool's
   * compiled `ParametersV1` must equal), so the pool backs the first
   * attestation straight after init.
   */
  daBondPoolLovelace?: bigint;
};

const encodeLinkedListRootDatum = (
  rootData: LinkedListNodeView["data"],
): string =>
  encodeLinkedListNodeView({
    key: "Empty",
    next: "Empty",
    data: rootData,
  });

const initRootOutputRedeemer =
  <T>(
    address: string,
    unit: string,
    label: string,
    schema: T,
  ): BuildTxWithRedeemer =>
  (ctx) =>
    Data.to(
      {
        Init: {
          output_index: requireUniqueOutputIndex(
            ctx.outputs,
            (output) =>
              output.address === address && (output.assets[unit] ?? 0n) === 1n,
            label,
          ),
        },
      } as never,
      schema as never,
    );

/**
 * Builds the unsigned transaction builder for initializing all Midgard contracts.
 *
 * @param lucid - The `LucidEvolution` API object.
 * @param initParams - Parameters for initializing all Midgard contracts.
 * @returns A promise that resolves to a `TxBuilder` instance.
 */
export const incompleteInitializationTxProgram = (
  lucid: LucidEvolution,
  params: InitializationParams,
): Effect.Effect<
  TxBuilder,
  Bech32DeserializationError | UnspecifiedNetworkError
> =>
  Effect.gen(function* () {
    const network = lucid.config().network;
    if (network === undefined) {
      return yield* Effect.fail(
        new UnspecifiedNetworkError({
          message: "Failed to build atomic protocol initialization",
          cause: "lucid.config().network is undefined",
        }),
      );
    }

    const { midgardValidators } = params;
    const history = midgardValidators.eventHistory;
    if (
      history === null ||
      history.deposit.list.policyId !== midgardValidators.deposit.policyId ||
      history.withdrawal.list.policyId !== midgardValidators.withdrawal.policyId
    )
      throw new Error(
        "Protocol initialization requires both declared history deployments",
      );
    const hubOracleDatum = yield* makeHubOracleDatum(midgardValidators);
    const encodedHubOracleDatum = Data.to(hubOracleDatum, HubOracleDatum);
    const stateQueueGenesisTime = params.validityRange.validTo - 1n;
    const genesisConfirmedState = makeGenesisConfirmedState(
      stateQueueGenesisTime,
    );

    const hubOracleUnit = toUnit(
      midgardValidators.hubOracle.policyId,
      HUB_ORACLE_ASSET_NAME,
    );
    const correctionLockUnit = toUnit(
      midgardValidators.hubOracle.policyId,
      CORRECTION_LOCK_ASSET_NAME,
    );
    const schedulerUnit = toUnit(
      midgardValidators.scheduler.policyId,
      SCHEDULER_ASSET_NAME,
    );
    const stateQueueUnit = toUnit(
      midgardValidators.stateQueue.policyId,
      STATE_QUEUE_ROOT_ASSET_NAME,
    );
    const registeredOperatorsUnit = toUnit(
      midgardValidators.registeredOperators.policyId,
      REGISTERED_OPERATORS_ROOT_ASSET_NAME,
    );
    const activeOperatorsUnit = toUnit(
      midgardValidators.activeOperators.policyId,
      ACTIVE_OPERATORS_ROOT_ASSET_NAME,
    );
    const retiredOperatorsUnit = toUnit(
      midgardValidators.retiredOperators.policyId,
      RETIRED_OPERATORS_ROOT_ASSET_NAME,
    );
    const fraudProofCatalogueUnit = toUnit(
      midgardValidators.fraudProofCatalogue.policyId,
      FRAUD_PROOF_CATALOGUE_ASSET_NAME,
    );
    const isCelestia = midgardValidators.daScheme === "celestia-v1";
    const committeeInit = isCelestia
      ? undefined
      : (() => {
          const { daParamsGovernor, daBondPool, availabilityChallenge } =
            midgardValidators;
          const { daParamsGovernorMinting, daBondPoolMinting } =
            params.referenceScripts;
          if (
            daParamsGovernor === undefined ||
            daBondPool === undefined ||
            availabilityChallenge === undefined ||
            params.daParams === undefined ||
            daParamsGovernorMinting === undefined ||
            daBondPoolMinting === undefined
          ) {
            throw new Error(
              "Committee-v1 protocol initialization requires daParamsGovernor, daBondPool, availabilityChallenge, daParams, and their minting reference scripts",
            );
          }
          return {
            daParamsGovernor,
            daBondPool,
            availabilityChallenge,
            daParams: params.daParams,
            daParamsGovernorMinting,
            daBondPoolMinting,
            daParamsGovernorAssets: {
              [daParamsUnit(daParamsGovernor)]: 1n,
            },
          };
        })();

    const hubOracleAssets = { [hubOracleUnit]: 1n };
    const coinsPerUtxoByte =
      lucid.config().protocolParameters?.coinsPerUtxoByte;
    if (coinsPerUtxoByte === undefined || coinsPerUtxoByte <= 0n) {
      throw new Error(
        "Protocol initialization requires live UTxO cost parameters",
      );
    }
    // Fund the lock for the largest Locked datum now. Lucid's automatic minimum
    // would fund only Idle, and the first correction would then have to top the
    // lock up (a correction may add ADA to the lock, never remove it). FraudProof
    // and AvailabilityChallenge carry equal-width 32-byte identities. All target
    // header hashes are 28 bytes.
    const correctionLockAssets = { [correctionLockUnit]: 1n };
    const correctionLockLovelace = calculateMinLovelaceFromUTxO(
      coinsPerUtxoByte,
      {
        address: midgardValidators.correctionLock.spendingScriptAddress,
        assets: { [correctionLockUnit]: 1n },
        txHash: "00".repeat(32),
        outputIndex: 0,
        datum: Data.to(
          {
            Locked: {
              target_header_hash: "00".repeat(28),
              correction_identity: {
                FraudProof: { fraud_proof_asset_name: "00".repeat(32) },
              },
            },
          },
          CorrectionLockDatum,
        ),
      },
    );
    const hubPolicyMintAssets = {
      ...hubOracleAssets,
      ...correctionLockAssets,
    };
    const schedulerAssets = { [schedulerUnit]: 1n };
    const stateQueueAssets = { [stateQueueUnit]: 1n };
    const registeredOperatorsAssets = { [registeredOperatorsUnit]: 1n };
    const activeOperatorsAssets = { [activeOperatorsUnit]: 1n };
    const retiredOperatorsAssets = { [retiredOperatorsUnit]: 1n };
    const fraudProofCatalogueAssets = { [fraudProofCatalogueUnit]: 1n };

    const tx = lucid
      .newTx()
      .validFrom(Number(params.validityRange.validFrom))
      .validTo(Number(params.validityRange.validTo))
      .collectFrom([params.oneShotNonceUTxO]);

    if (committeeInit !== undefined) {
      tx.mintAssets(
        committeeInit.daParamsGovernorAssets,
        Data.void(),
      ).pay.ToContract(
        committeeInit.daParamsGovernor.spendingScriptAddress,
        {
          kind: "inline",
          value: Data.to(committeeInit.daParams, DaParamsDatum),
        },
        committeeInit.daParamsGovernorAssets,
      );
    }

    tx.mintAssets(hubPolicyMintAssets, Data.void())
      .pay.ToAddressWithData(
        credentialToAddress(
          network,
          scriptHashToCredential(midgardValidators.hubOracle.policyId),
        ),
        { kind: "inline", value: encodedHubOracleDatum },
        hubOracleAssets,
      )
      .mintAssets(schedulerAssets, Data.to("Init", SchedulerMintRedeemer))
      .pay.ToContract(
        midgardValidators.scheduler.spendingScriptAddress,
        {
          kind: "inline",
          value: Data.to(INITIAL_SCHEDULER_DATUM, SchedulerDatum),
        },
        schedulerAssets,
      )
      .mintAssets(stateQueueAssets, ((ctx) =>
        Data.to(
          {
            InitV1: {
              output_index: requireUniqueOutputIndex(
                ctx.outputs,
                (output) =>
                  output.address ===
                    midgardValidators.stateQueue.spendingScriptAddress &&
                  (output.assets[stateQueueUnit] ?? 0n) === 1n,
                "state-queue root",
              ),
            },
          },
          StateQueueRedeemer,
        )) satisfies BuildTxWithRedeemer)
      .pay.ToContract(
        midgardValidators.stateQueue.spendingScriptAddress,
        {
          kind: "inline",
          value: encodeLinkedListRootDatum(
            castConfirmedStateToData(
              genesisConfirmedState,
            ) as LinkedListNodeView["data"],
          ),
        },
        // Fund the root at the floor, which covers the ledger minimum of its
        // linked shape, larger than this unlinked genesis datum. Lucid's
        // automatic minimum would fund only the unlinked datum, and the first
        // commit would then have to top the root up (the commit arm lets a
        // root anchor gain lovelace, never lose it).
        { ...stateQueueAssets, lovelace: STATE_QUEUE_NODE_MIN_LOVELACE },
      )
      .mintAssets(
        registeredOperatorsAssets,
        initRootOutputRedeemer(
          midgardValidators.registeredOperators.spendingScriptAddress,
          registeredOperatorsUnit,
          "registered-operators root",
          RegisteredOperatorMintRedeemer,
        ),
      )
      .pay.ToContract(
        midgardValidators.registeredOperators.spendingScriptAddress,
        { kind: "inline", value: encodeLinkedListRootDatum("") },
        registeredOperatorsAssets,
      )
      .mintAssets(
        activeOperatorsAssets,
        initRootOutputRedeemer(
          midgardValidators.activeOperators.spendingScriptAddress,
          activeOperatorsUnit,
          "active-operators root",
          ActiveOperatorMintRedeemer,
        ),
      )
      .pay.ToContract(
        midgardValidators.activeOperators.spendingScriptAddress,
        { kind: "inline", value: encodeLinkedListRootDatum("") },
        activeOperatorsAssets,
      )
      .mintAssets(
        retiredOperatorsAssets,
        initRootOutputRedeemer(
          midgardValidators.retiredOperators.spendingScriptAddress,
          retiredOperatorsUnit,
          "retired-operators root",
          RetiredOperatorMintRedeemer,
        ),
      )
      .pay.ToContract(
        midgardValidators.retiredOperators.spendingScriptAddress,
        { kind: "inline", value: encodeLinkedListRootDatum("") },
        retiredOperatorsAssets,
      )
      .mintAssets(
        fraudProofCatalogueAssets,
        Data.to("Init", FraudProofCatalogueMintRedeemer),
      )
      .pay.ToAddressWithData(
        midgardValidators.fraudProofCatalogue.spendingScriptAddress,
        {
          kind: "inline",
          value: Data.to(
            params.fraudProofCatalogueMerkleRoot,
            FraudProofCatalogueDatum,
          ),
        },
        fraudProofCatalogueAssets,
      )
      .pay.ToContract(
        midgardValidators.correctionLock.spendingScriptAddress,
        {
          kind: "inline",
          value: Data.to("Idle", CorrectionLockDatum),
        },
        { ...correctionLockAssets, lovelace: correctionLockLovelace },
      );

    for (const validator of [
      midgardValidators.daVerifier,
      midgardValidators.reserve,
      midgardValidators.stateQueue.yields.commit,
      midgardValidators.stateQueue.yields.unavailableTimeout,
      midgardValidators.stateQueue.yields.fraudRemoval,
      midgardValidators.stateQueue.yields.merge,
      midgardValidators.fraudProofContracts.validationTraceDispute.yields
        .valueAndMintAssetFold,
      midgardValidators.fraudProofContracts.minAda.yields.tx,
      ...(committeeInit === undefined
        ? []
        : Object.values(committeeInit.availabilityChallenge.yields)),
    ]) {
      tx.register.Stake(
        scriptRewardAddress(network, validator.withdrawalScript),
      );
    }

    appendEventHistoryInitialization(lucid, tx, {
      contracts: history,
      nonce: params.oneShotNonceUTxO,
      validFrom: Number(params.validityRange.validFrom),
      validTo: Number(params.validityRange.validTo),
      referenceScripts: {
        deposit: params.referenceScripts.depositHistory,
        withdrawal: params.referenceScripts.withdrawalHistory,
      },
    });

    if (committeeInit !== undefined) {
      // The pool's init_ref is the hub one-shot this transaction already spends.
      // Its first funding is one bond above the floor, so the pool backs the
      // first attestation without a separate top-up.
      const { daBondPoolFloorLovelace, daBondLovelace } =
        DA_AVAILABILITY_PROFILE_BOND_AMOUNTS;
      appendDaBondPoolInitialization(tx, {
        poolValidator: committeeInit.daBondPool,
        floorLovelace: daBondPoolFloorLovelace,
        lovelace:
          params.daBondPoolLovelace ?? daBondPoolFloorLovelace + daBondLovelace,
        referenceScript: committeeInit.daBondPoolMinting,
      });
    }

    // The case configuration's one-shot nonce is the same hub one-shot.
    appendValidationCaseConfigInitialization(tx, {
      network,
      contracts: midgardValidators.fraudProofContracts.validationTraceDispute,
      referenceScript: params.referenceScripts.validationCaseConfigMinting,
    });

    return tx.readFrom([
      ...(committeeInit === undefined
        ? []
        : [committeeInit.daParamsGovernorMinting]),
      params.referenceScripts.hubOracleMinting,
      params.referenceScripts.schedulerMinting,
      params.referenceScripts.stateQueueMinting,
      params.referenceScripts.registeredOperatorsMinting,
      params.referenceScripts.activeOperatorsMinting,
      params.referenceScripts.retiredOperatorsMinting,
      params.referenceScripts.fraudProofCatalogueMinting,
    ]);
  });
