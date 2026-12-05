import { generateKeyPairSync, sign } from "node:crypto";
import { readFileSync } from "node:fs";

import {
  Constr,
  Data,
  Emulator,
  generateEmulatorAccount,
  Lucid,
  paymentCredentialOf,
  toUnit,
  walletFromSeed,
} from "@lucid-evolution/lucid";
import { blake2b } from "@noble/hashes/blake2.js";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import {
  availabilityResponseGeometry,
  buildCelestiaDaVerifierValidator,
  buildCommitteeDaVerifierValidator,
  buildDaAvailabilityCommitment,
  DA_AVAILABILITY_CHALLENGER_BOND_LOVELACE_MEASUREMENT_CANDIDATE,
  DA_AVAILABILITY_PROFILE_BOND_AMOUNTS,
  DA_AVAILABILITY_RESPONSE_GEOMETRY_MEASUREMENT_CANDIDATE,
  DA_BOND_POOL_ASSET_NAME,
  DA_PARAMS_ASSET_NAME,
  daAvailabilityAttestationMessage,
  daAvailabilityCommitmentHash,
  daAvailabilityParameters,
  DaParamsDatum,
  decodeCelestiaDaCommitment,
  encodeCelestiaDaCommitment,
  encodeDaAttestationSignatureWitnesses,
  encodeDaBondPoolDatum,
  makeCelestiaDaCommitProof,
  makeCommitteeDaCommitProof,
  parseFaultProofBlueprint,
  scriptRewardAddress,
} from "../src/index.js";
import {
  alwaysAuthenticated,
  alwaysSucceedsBlueprintPath,
  EMULATOR_PROTOCOL_PARAMETERS,
  readBlueprint,
  realBlueprintPath,
} from "./state-queue.state-queue-operator-funding-inputs.js";

const realBlueprint = parseFaultProofBlueprint(
  JSON.parse(readFileSync(realBlueprintPath, "utf8")) as unknown,
);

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

describe("da_verifier unit codecs and witness packing", () => {
  it("packs Ed25519 signature witnesses in strictly ascending signer-index order", async () => {
    const packed = await Effect.runPromise(
      encodeDaAttestationSignatureWitnesses([
        { signerIndex: 2, signatureHex: "bb".repeat(64) },
        { signerIndex: 0, signatureHex: "aa".repeat(64) },
      ]),
    );
    expect(packed).toBe(`00${"aa".repeat(64)}02${"bb".repeat(64)}`);

    const dup = await Effect.runPromise(
      Effect.either(
        encodeDaAttestationSignatureWitnesses([
          { signerIndex: 1, signatureHex: "aa".repeat(64) },
          { signerIndex: 1, signatureHex: "bb".repeat(64) },
        ]),
      ),
    );
    expect(dup._tag).toBe("Left");
    if (dup._tag === "Left") {
      expect(dup.left.reason).toBe("duplicate_signature_witness");
    }
  });

  it("round-trips 40-byte Celestia commitments and rejects invalid heights/lengths", () => {
    const shareCommitment = Buffer.alloc(32, 0x7a);
    const encoded = encodeCelestiaDaCommitment(1_234_567n, shareCommitment);
    expect(encoded).toHaveLength(40);
    expect(decodeCelestiaDaCommitment(encoded)).toEqual({
      height: 1_234_567n,
      shareCommitment,
    });
    expect(() => encodeCelestiaDaCommitment(0n, shareCommitment)).toThrow();
    expect(() => encodeCelestiaDaCommitment(1n, Buffer.alloc(31))).toThrow();
    expect(() => decodeCelestiaDaCommitment(Buffer.alloc(39))).toThrow();
    expect(() => decodeCelestiaDaCommitment(Buffer.alloc(40))).toThrow();
  });
});

describe("da_verifier real Plutus V3 UPLC emulator evaluation", () => {
  it("accepts valid committee quorum + bonded pool and rejects below-quorum / under-backed pool", async () => {
    const alwaysBlueprint = readBlueprint(alwaysSucceedsBlueprintPath);
    const daParamsGovernor = alwaysAuthenticated(alwaysBlueprint, "scheduler");
    const daBondPool = alwaysAuthenticated(alwaysBlueprint, "settlement");
    const hubOracle = { policyId: "11".repeat(28) };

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

    const account = generateEmulatorAccount({ lovelace: 1_000_000_000_000n });
    const emulator = new Emulator([account], EMULATOR_PROTOCOL_PARAMETERS);
    const lucid = await Lucid(emulator, "Preprod");
    lucid.selectWallet.fromSeed(account.seedPhrase);

    const daParamsUnit = toUnit(
      daParamsGovernor.policyId,
      DA_PARAMS_ASSET_NAME,
    );
    const poolUnit = toUnit(daBondPool.policyId, DA_BOND_POOL_ASSET_NAME);
    const verifierRewardAddress = scriptRewardAddress(
      "Preprod",
      committeeVerifier.withdrawalScript,
    );

    // Seed DaParams UTxO, a well-funded Bonded pool UTxO, an under-backed Bonded pool UTxO,
    // and register the committee da_verifier stake credential.
    const setupTx = await lucid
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
      .register.Stake(verifierRewardAddress)
      .attach.Script(daParamsGovernor.mintingScript)
      .attach.Script(daBondPool.mintingScript)
      .complete({ localUPLCEval: true });
    await lucid.awaitTx(
      await (await setupTx.sign.withWallet().complete()).submit(),
    );
    emulator.awaitBlock(1);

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

    const headerHash = "22".repeat(28);
    const commitment = buildDaAvailabilityCommitment({
      deploymentIdentity: hubOracle.policyId,
      headerHash,
      payload: Uint8Array.from({ length: 1_024 }, (_, i) => i % 256),
      responseGeometry: PARAMETERS.response_geometry,
    });
    const message = daAvailabilityAttestationMessage(commitment);
    const sig0 = sign(null, message, signers[0]!.privateKey).toString("hex");
    const sig2 = sign(null, message, signers[2]!.privateKey).toString("hex");
    const quorumWitnessesHex = await Effect.runPromise(
      encodeDaAttestationSignatureWitnesses([
        { signerIndex: 0, signatureHex: sig0 },
        { signerIndex: 2, signatureHex: sig2 },
      ]),
    );

    const validProof = makeCommitteeDaCommitProof({
      verifierScriptHash: committeeVerifier.withdrawalScriptHash,
      availabilityCommitment: commitment,
      daParamsOutRef: {
        txHash: daParamsUtxo!.txHash,
        outputIndex: daParamsUtxo!.outputIndex,
      },
      poolOutRef: {
        txHash: backedPoolUtxo.txHash,
        outputIndex: backedPoolUtxo.outputIndex,
      },
      signaturesHex: quorumWitnessesHex,
    });
    expect(validProof.daCommitment.toString("hex")).toBe(
      daAvailabilityCommitmentHash(commitment),
    );

    // Positive: 2-of-3 Ed25519 quorum + bonded backed pool succeeds under localUPLCEval.
    const refIndex = (
      refs: readonly { txHash: string; outputIndex: number }[],
      target: { txHash: string; outputIndex: number },
    ) => {
      const sorted = [...refs].sort((a, b) =>
        a.txHash !== b.txHash
          ? a.txHash < b.txHash
            ? -1
            : 1
          : a.outputIndex - b.outputIndex,
      );
      return sorted.findIndex(
        (r) =>
          r.txHash === target.txHash && r.outputIndex === target.outputIndex,
      );
    };
    const validWithdrawTx = await lucid
      .newTx()
      .readFrom([daParamsUtxo!, backedPoolUtxo])
      .withdraw(verifierRewardAddress, 0n, (ctx) =>
        validProof.encodeVerifierRedeemer({
          refInputIndexOf: (outRef) => refIndex(ctx.referenceInputs, outRef),
        }),
      )
      .attach.Script(committeeVerifier.withdrawalScript)
      .complete({ localUPLCEval: true });
    await lucid.awaitTx(
      await (await validWithdrawTx.sign.withWallet().complete()).submit(),
    );

    // Negative 1: below threshold (only 1-of-3 witness) is rejected by Plutus V3 evaluator.
    const singleWitnessHex = await Effect.runPromise(
      encodeDaAttestationSignatureWitnesses([
        { signerIndex: 0, signatureHex: sig0 },
      ]),
    );
    const belowThresholdProof = makeCommitteeDaCommitProof({
      verifierScriptHash: committeeVerifier.withdrawalScriptHash,
      availabilityCommitment: commitment,
      daParamsOutRef: {
        txHash: daParamsUtxo!.txHash,
        outputIndex: daParamsUtxo!.outputIndex,
      },
      poolOutRef: {
        txHash: backedPoolUtxo.txHash,
        outputIndex: backedPoolUtxo.outputIndex,
      },
      signaturesHex: singleWitnessHex,
    });
    await expect(
      lucid
        .newTx()
        .readFrom([daParamsUtxo!, backedPoolUtxo])
        .withdraw(verifierRewardAddress, 0n, (ctx) =>
          belowThresholdProof.encodeVerifierRedeemer({
            refInputIndexOf: (outRef) => refIndex(ctx.referenceInputs, outRef),
          }),
        )
        .attach.Script(committeeVerifier.withdrawalScript)
        .complete({ localUPLCEval: true }),
    ).rejects.toThrow(/EvalError|validator|script|UPLC|failed/iu);

    // Negative 2: under-backed bond pool is rejected by Plutus V3 evaluator.
    const underBackedProof = makeCommitteeDaCommitProof({
      verifierScriptHash: committeeVerifier.withdrawalScriptHash,
      availabilityCommitment: commitment,
      daParamsOutRef: {
        txHash: daParamsUtxo!.txHash,
        outputIndex: daParamsUtxo!.outputIndex,
      },
      poolOutRef: {
        txHash: underBackedPoolUtxo.txHash,
        outputIndex: underBackedPoolUtxo.outputIndex,
      },
      signaturesHex: quorumWitnessesHex,
    });
    await expect(
      lucid
        .newTx()
        .readFrom([daParamsUtxo!, underBackedPoolUtxo])
        .withdraw(verifierRewardAddress, 0n, (ctx) =>
          underBackedProof.encodeVerifierRedeemer({
            refInputIndexOf: (outRef) => refIndex(ctx.referenceInputs, outRef),
          }),
        )
        .attach.Script(committeeVerifier.withdrawalScript)
        .complete({ localUPLCEval: true }),
    ).rejects.toThrow(/EvalError|validator|script|UPLC|failed/iu);

    // Negative 3: forged Ed25519 signature is rejected by Plutus V3 evaluator.
    const forgedSig2 = `${(parseInt(sig2.slice(0, 2), 16) ^ 0xff).toString(16).padStart(2, "0")}${sig2.slice(2)}`;
    const forgedWitnessesHex = await Effect.runPromise(
      encodeDaAttestationSignatureWitnesses([
        { signerIndex: 0, signatureHex: sig0 },
        { signerIndex: 2, signatureHex: forgedSig2 },
      ]),
    );
    const forgedProof = makeCommitteeDaCommitProof({
      verifierScriptHash: committeeVerifier.withdrawalScriptHash,
      availabilityCommitment: commitment,
      daParamsOutRef: {
        txHash: daParamsUtxo!.txHash,
        outputIndex: daParamsUtxo!.outputIndex,
      },
      poolOutRef: {
        txHash: backedPoolUtxo.txHash,
        outputIndex: backedPoolUtxo.outputIndex,
      },
      signaturesHex: forgedWitnessesHex,
    });
    await expect(
      lucid
        .newTx()
        .readFrom([daParamsUtxo!, backedPoolUtxo])
        .withdraw(verifierRewardAddress, 0n, (ctx) =>
          forgedProof.encodeVerifierRedeemer({
            refInputIndexOf: (outRef) => refIndex(ctx.referenceInputs, outRef),
          }),
        )
        .attach.Script(committeeVerifier.withdrawalScript)
        .complete({ localUPLCEval: true }),
    ).rejects.toThrow(/EvalError|validator|script|UPLC|failed/iu);
  }, 60_000);

  it("accepts valid 40-byte celestia commitment signed by celestia_authority and rejects missing/wrong signer or malformed fields", async () => {
    const account = generateEmulatorAccount({ lovelace: 100_000_000n });
    const authority = generateEmulatorAccount({ lovelace: 0n });
    const authorityWallet = walletFromSeed(authority.seedPhrase, {
      network: "Preprod",
    });
    const authorityKeyHash = paymentCredentialOf(authorityWallet.address).hash;
    const otherKeyHash = paymentCredentialOf(account.address).hash;
    expect(authorityKeyHash).not.toBe(otherKeyHash);

    expect(() =>
      buildCelestiaDaVerifierValidator(realBlueprint, "deadbeef"),
    ).toThrow(/Invalid celestia_authority key hash/u);

    const celestiaVerifier = buildCelestiaDaVerifierValidator(
      realBlueprint,
      authorityKeyHash,
    );
    const emulator = new Emulator([account], EMULATOR_PROTOCOL_PARAMETERS);
    const lucid = await Lucid(emulator, "Preprod");
    lucid.selectWallet.fromSeed(account.seedPhrase);

    const rewardAddress = scriptRewardAddress(
      "Preprod",
      celestiaVerifier.withdrawalScript,
    );
    const regTx = await lucid
      .newTx()
      .register.Stake(rewardAddress)
      .complete({ localUPLCEval: true });
    await lucid.awaitTx(
      await (await regTx.sign.withWallet().complete()).submit(),
    );
    emulator.awaitBlock(1);

    const validProof = makeCelestiaDaCommitProof({
      verifierScriptHash: celestiaVerifier.withdrawalScriptHash,
      headerHash: "33".repeat(28),
      height: 42n,
      shareCommitment: Buffer.alloc(32, 0xab),
      authorityKeyHash,
    });
    expect(validProof.extraRequiredSigners).toEqual([authorityKeyHash]);

    // Positive: distinct celestia_authority in required_signers + co-signed with authority private key.
    const okTx = await lucid
      .newTx()
      .withdraw(rewardAddress, 0n, () =>
        validProof.encodeVerifierRedeemer({
          refInputIndexOf: () => 0,
        }),
      )
      .addSignerKey(authorityKeyHash)
      .attach.Script(celestiaVerifier.withdrawalScript)
      .complete({ localUPLCEval: true });
    okTx.sign.withPrivateKey(authorityWallet.paymentKey);
    await lucid.awaitTx(
      await (await okTx.sign.withWallet().complete()).submit(),
    );

    // Negative: missing celestia_authority in required_signers is rejected.
    await expect(
      lucid
        .newTx()
        .withdraw(rewardAddress, 0n, () =>
          validProof.encodeVerifierRedeemer({
            refInputIndexOf: () => 0,
          }),
        )
        .attach.Script(celestiaVerifier.withdrawalScript)
        .complete({ localUPLCEval: true }),
    ).rejects.toThrow(/EvalError|validator|script|UPLC|failed/iu);

    // Negative: wrong signer in required_signers is rejected.
    await expect(
      lucid
        .newTx()
        .withdraw(rewardAddress, 0n, () =>
          validProof.encodeVerifierRedeemer({
            refInputIndexOf: () => 0,
          }),
        )
        .addSignerKey(otherKeyHash)
        .attach.Script(celestiaVerifier.withdrawalScript)
        .complete({ localUPLCEval: true }),
    ).rejects.toThrow(/EvalError|validator|script|UPLC|failed/iu);

    // Negative: height == 0 in 40B commitment is rejected even when signed by celestia_authority.
    const zeroHeightRedeemer = Data.to(
      new Constr(0, [
        "33".repeat(28),
        `${"00".repeat(8)}${"ab".repeat(32)}`,
        0n,
      ]),
    );
    await expect(
      lucid
        .newTx()
        .withdraw(rewardAddress, 0n, zeroHeightRedeemer)
        .addSignerKey(authorityKeyHash)
        .attach.Script(celestiaVerifier.withdrawalScript)
        .complete({ localUPLCEval: true }),
    ).rejects.toThrow(/EvalError|validator|script|UPLC|failed/iu);

    // Negative: wrong length (32B instead of 40B) is rejected even when signed by celestia_authority.
    const wrongLenRedeemer = Data.to(
      new Constr(0, ["33".repeat(28), "ab".repeat(32), 0n]),
    );
    await expect(
      lucid
        .newTx()
        .withdraw(rewardAddress, 0n, wrongLenRedeemer)
        .addSignerKey(authorityKeyHash)
        .attach.Script(celestiaVerifier.withdrawalScript)
        .complete({ localUPLCEval: true }),
    ).rejects.toThrow(/EvalError|validator|script|UPLC|failed/iu);

    // Negative: invalid header_hash length (32B instead of 28B) is rejected even when signed by celestia_authority.
    const badHeaderLenRedeemer = Data.to(
      new Constr(0, [
        "33".repeat(32),
        `${"00".repeat(7)}2a${"ab".repeat(32)}`,
        0n,
      ]),
    );
    await expect(
      lucid
        .newTx()
        .withdraw(rewardAddress, 0n, badHeaderLenRedeemer)
        .addSignerKey(authorityKeyHash)
        .attach.Script(celestiaVerifier.withdrawalScript)
        .complete({ localUPLCEval: true }),
    ).rejects.toThrow(/EvalError|validator|script|UPLC|failed/iu);
  }, 60_000);
});
