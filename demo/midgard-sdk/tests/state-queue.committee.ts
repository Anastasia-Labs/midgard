import { generateKeyPairSync, sign } from "node:crypto";

import type { L1SlotConfig } from "@al-ft/midgard-core/l1-slot-config";
import { Data, type LucidEvolution, toUnit } from "@lucid-evolution/lucid";
import { blake2b } from "@noble/hashes/blake2.js";
import { Effect } from "effect";

import {
  availabilityResponseGeometry,
  buildCommitteeDaVerifierValidator,
  buildDaAvailabilityCommitment,
  DA_AVAILABILITY_CHALLENGER_BOND_LOVELACE_MEASUREMENT_CANDIDATE,
  DA_AVAILABILITY_PROFILE_BOND_AMOUNTS,
  DA_AVAILABILITY_RESPONSE_GEOMETRY_MEASUREMENT_CANDIDATE,
  DA_BOND_POOL_ASSET_NAME,
  DA_PARAMS_ASSET_NAME,
  daAvailabilityAttestationMessage,
  daAvailabilityParameters,
  DaParamsDatum,
  encodeDaAttestationSignatureWitnesses,
  encodeDaBondPoolDatum,
  makeCommitteeDaCommitProof,
  parseFaultProofBlueprint,
  scriptRewardAddress,
} from "../src/index.js";
import { MidgardProtocolParams } from "../src/protocol-parameters.js";
import {
  alwaysAuthenticated,
  alwaysSucceedsBlueprintPath,
  readBlueprint,
  realBlueprintPath,
} from "./state-queue.state-queue-operator-funding-inputs.js";

const PARAMETERS = daAvailabilityParameters({
  responseGeometry: availabilityResponseGeometry(
    DA_AVAILABILITY_RESPONSE_GEOMETRY_MEASUREMENT_CANDIDATE,
  ),
  ...DA_AVAILABILITY_PROFILE_BOND_AMOUNTS,
  challengerBondLovelace:
    DA_AVAILABILITY_CHALLENGER_BOND_LOVELACE_MEASUREMENT_CANDIDATE,
  maxOpenFeeLovelace: 500_000n,
  maxPublicationFeeLovelace: 500_000n,
  maxSettlementFeeLovelace: 500_000n,
  maxCloseFeeLovelace: 1_000_000n,
  maxTimeoutFeeLovelace: 1_200_000n,
});

const ed25519KeyPair = () => {
  const { publicKey, privateKey } = generateKeyPairSync("ed25519");
  const rawPub = publicKey
    .export({ format: "der", type: "spki" })
    .subarray(-32);
  return {
    publicKeyHex: Buffer.from(rawPub).toString("hex"),
    privateKey,
  };
};

export const makeCommittee = (hubOracle: { policyId: string }) => {
  const realBlueprint = parseFaultProofBlueprint(
    readBlueprint(realBlueprintPath),
  );
  const alwaysBlueprint = readBlueprint(alwaysSucceedsBlueprintPath);
  const daParamsGovernor = alwaysAuthenticated(alwaysBlueprint, "scheduler");
  const daBondPool = alwaysAuthenticated(alwaysBlueprint, "state_queue");

  const committeeVerifier = buildCommitteeDaVerifierValidator(
    realBlueprint,
    { daParamsGovernor, hubOracle, daBondPool },
    PARAMETERS,
  );

  const signers = [ed25519KeyPair(), ed25519KeyPair(), ed25519KeyPair()].sort(
    (a, b) =>
      a.publicKeyHex < b.publicKeyHex
        ? -1
        : a.publicKeyHex > b.publicKeyHex
          ? 1
          : 0,
  );
  const committeeHex = signers.map((s) => s.publicKeyHex).join("");
  const committeeSignersHash = Buffer.from(
    blake2b(Buffer.from(committeeHex, "hex"), { dkLen: 32 }),
  ).toString("hex");
  const daParamsDatum: DaParamsDatum = {
    committee: committeeHex,
    committee_signers_hash: committeeSignersHash,
    da_threshold: 2n,
    owners: ["11".repeat(28)],
    update_threshold: 1n,
  };

  return {
    committeeVerifier,
    seed: async (lucid: LucidEvolution, register = false) => {
      const daParamsUnit = toUnit(
        daParamsGovernor.policyId,
        DA_PARAMS_ASSET_NAME,
      );
      const poolUnit = toUnit(daBondPool.policyId, DA_BOND_POOL_ASSET_NAME);
      const verifierRewardAddress = scriptRewardAddress(
        lucid.config().network!,
        committeeVerifier.withdrawalScript,
      );

      // Seed DaParams UTxO, a well-funded Bonded pool UTxO, an under-backed Bonded pool UTxO,
      // and register the committee da_verifier stake credential.
      const setup = lucid
        .newTx()
        .mintAssets({ [daParamsUnit]: 1n }, Data.void())
        .mintAssets({ [poolUnit]: 2n }, Data.void())
        .pay.ToContract(
          daParamsGovernor.spendingScriptAddress,
          { kind: "inline", value: Data.to(daParamsDatum, DaParamsDatum) },
          { lovelace: 5_000_000n, [daParamsUnit]: 1n },
        )
        .pay.ToContract(
          daBondPool.spendingScriptAddress,
          { kind: "inline", value: encodeDaBondPoolDatum("Bonded") },
          {
            lovelace:
              PARAMETERS.da_bond_pool_floor_lovelace +
              PARAMETERS.da_bond_lovelace,
            [poolUnit]: 1n,
          },
        )
        .pay.ToContract(
          daBondPool.spendingScriptAddress,
          { kind: "inline", value: encodeDaBondPoolDatum("Bonded") },
          {
            lovelace: PARAMETERS.da_bond_pool_floor_lovelace,
            [poolUnit]: 1n,
          },
        )

        .attach.Script(daParamsGovernor.mintingScript)
        .attach.Script(daBondPool.mintingScript);
      if (register) setup.register.Stake(verifierRewardAddress);
      const setupTx = await setup.complete({ localUPLCEval: true });
      await lucid.awaitTx(
        await (await setupTx.sign.withWallet().complete()).submit(),
      );

      const [daParamsUtxo] = await lucid.utxosAtWithUnit(
        daParamsGovernor.spendingScriptAddress,
        daParamsUnit,
      );
      const poolUtxos = await lucid.utxosAtWithUnit(
        daBondPool.spendingScriptAddress,
        poolUnit,
      );
      const backedPoolUtxo = poolUtxos.find(
        (u) =>
          u.assets.lovelace ===
          PARAMETERS.da_bond_pool_floor_lovelace + PARAMETERS.da_bond_lovelace,
      )!;
      const underBackedPoolUtxo = poolUtxos.find(
        (u) => u.assets.lovelace === PARAMETERS.da_bond_pool_floor_lovelace,
      )!;

      const commitment = (headerHash: string) =>
        buildDaAvailabilityCommitment({
          deploymentIdentity: hubOracle.policyId,
          headerHash,
          payload: Uint8Array.from({ length: 1_024 }, (_, i) => i % 256),
          responseGeometry: PARAMETERS.response_geometry,
        });

      const signatures = (
        entry: ReturnType<typeof commitment>,
        blockTime: bigint,
        indices = [0, 2],
      ) =>
        Effect.runPromise(
          encodeDaAttestationSignatureWitnesses(
            indices.map((signerIndex) => ({
              signerIndex,
              signatureHex: sign(
                null,
                daAvailabilityAttestationMessage(entry, blockTime),
                signers[signerIndex]!.privateKey,
              ).toString("hex"),
            })),
          ),
        );
      const proof = (
        entry: ReturnType<typeof commitment>,
        signaturesHex: string,
        pool = backedPoolUtxo,
      ) =>
        makeCommitteeDaCommitProof({
          verifierScriptHash: committeeVerifier.withdrawalScriptHash,
          availabilityCommitment: entry,
          daParamsOutRef: daParamsUtxo!,
          poolOutRef: pool,
          signaturesHex,
        });
      return {
        commitment,
        signatures,
        proof,
        daParamsUtxo: daParamsUtxo!,
        backedPoolUtxo,
        underBackedPoolUtxo,
        verifierRewardAddress,
      };
    },
  };
};

export const setupProtocolParams = (policyId: string, cfg: L1SlotConfig) =>
  Data.to(
    {
      updater_script_hash: policyId,
      updater_data: 0n,
      min_fee_a: 44n,
      min_fee_b: 155381n,
      pending_fee_update: null,
      l1_slot_config: {
        zero_time: BigInt(cfg.zeroTime),
        zero_slot: BigInt(cfg.zeroSlot),
        slot_length: BigInt(cfg.slotLength),
      },
      protocol_treasury_credential: {
        ScriptCredential: [policyId],
      },
      operator_allow_list: null,
    },
    MidgardProtocolParams,
  );
