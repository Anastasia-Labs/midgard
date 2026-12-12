import { generateKeyPairSync, sign } from "node:crypto";
import { readFileSync } from "node:fs";

import {
  type BuildTxWithRedeemer,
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
  type DaCommitProof,
  DaParamsDatum,
  daVerifierWithdrawal,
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
    const daBondPool = alwaysAuthenticated(alwaysBlueprint, "state_queue");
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

    const commitment = (headerHash: string) =>
      buildDaAvailabilityCommitment({
        deploymentIdentity: hubOracle.policyId,
        headerHash,
        payload: Uint8Array.from({ length: 1_024 }, (_, i) => i % 256),
        responseGeometry: PARAMETERS.response_geometry,
      });
    const first = commitment("22".repeat(28));
    const second = commitment("33".repeat(28));
    const signatures = (entry: typeof first, indices = [0, 2]) =>
      Effect.runPromise(
        encodeDaAttestationSignatureWitnesses(
          indices.map((signerIndex) => ({
            signerIndex,
            signatureHex: sign(
              null,
              daAvailabilityAttestationMessage(entry),
              signers[signerIndex]!.privateKey,
            ).toString("hex"),
          })),
        ),
      );
    const proof = (
      entry: typeof first,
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
    const withdraw = (
      proofs: readonly DaCommitProof[],
      pool = backedPoolUtxo,
    ) =>
      lucid
        .newTx()
        .readFrom([daParamsUtxo!, pool])
        .withdraw(verifierRewardAddress, 0n, daVerifierWithdrawal(proofs))
        .attach.Script(committeeVerifier.withdrawalScript)
        .complete({ localUPLCEval: true });

    const quorum = await signatures(first);
    const validProof = proof(first, quorum);
    expect(validProof.daCommitment.toString("hex")).toBe(
      daAvailabilityCommitmentHash(first),
    );
    const validWithdrawTx = await withdraw([
      validProof,
      proof(second, await signatures(second)),
    ]);
    await lucid.awaitTx(
      await (await validWithdrawTx.sign.withWallet().complete()).submit(),
    );

    const refused = /failed script execution Withdraw/iu;
    await expect(
      withdraw([proof(first, await signatures(first, [0]))]),
    ).rejects.toThrow(refused);
    await expect(
      withdraw(
        [proof(first, quorum, underBackedPoolUtxo)],
        underBackedPoolUtxo,
      ),
    ).rejects.toThrow(refused);

    // Signatures for the first child cannot authenticate the second child.
    await expect(withdraw([validProof, proof(second, quorum)])).rejects.toThrow(
      refused,
    );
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
      .withdraw(rewardAddress, 0n, daVerifierWithdrawal([validProof]))
      .addSignerKey(authorityKeyHash)
      .attach.Script(celestiaVerifier.withdrawalScript)
      .complete({ localUPLCEval: true });
    okTx.sign.withPrivateKey(authorityWallet.paymentKey);
    await lucid.awaitTx(
      await (await okTx.sign.withWallet().complete()).submit(),
    );

    const validRedeemer = daVerifierWithdrawal([validProof]);
    const expectCelestiaRejected = (
      redeemer: string | BuildTxWithRedeemer,
      signerKey?: string,
    ) => {
      let tx = lucid.newTx().withdraw(rewardAddress, 0n, redeemer);
      if (signerKey !== undefined) tx = tx.addSignerKey(signerKey);
      return expect(
        tx.attach
          .Script(celestiaVerifier.withdrawalScript)
          .complete({ localUPLCEval: true }),
      ).rejects.toThrow(/EvalError|validator|script|UPLC|failed/iu);
    };

    await expectCelestiaRejected(Data.to([]), authorityKeyHash);

    // Negative: missing or wrong celestia_authority in required_signers is rejected.
    await expectCelestiaRejected(validRedeemer);
    await expectCelestiaRejected(validRedeemer, otherKeyHash);

    // Negative: height == 0, wrong commitment length (32B), and wrong header_hash length (32B)
    // are all rejected even when signed by celestia_authority.
    for (const [headerHash, daCommitment] of [
      ["33".repeat(28), `${"00".repeat(8)}${"ab".repeat(32)}`],
      ["33".repeat(28), "ab".repeat(32)],
      ["33".repeat(32), `${"00".repeat(7)}2a${"ab".repeat(32)}`],
    ] as const) {
      await expectCelestiaRejected(
        Data.to([new Constr(0, [headerHash, daCommitment, 0n])]),
        authorityKeyHash,
      );
    }
  }, 60_000);
});
