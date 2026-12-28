import { readFileSync } from "node:fs";

import {
  type BuildTxWithRedeemer,
  Constr,
  Data,
  Emulator,
  generateEmulatorAccount,
  Lucid,
  paymentCredentialOf,
  walletFromSeed,
} from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { describe, expect, it } from "vitest";

import {
  buildCelestiaDaVerifierValidator,
  daAvailabilityCommitmentHash,
  type DaCommitProof,
  daVerifierWithdrawal,
  decodeCelestiaDaCommitment,
  encodeCelestiaDaCommitment,
  encodeDaAttestationSignatureWitnesses,
  makeCelestiaDaCommitProof,
  parseFaultProofBlueprint,
  scriptRewardAddress,
} from "../src/index.js";
import { makeCommittee } from "./state-queue.committee.js";
import {
  EMULATOR_PROTOCOL_PARAMETERS,
  realBlueprintPath,
} from "./state-queue.state-queue-operator-funding-inputs.js";
const realBlueprint = parseFaultProofBlueprint(
  JSON.parse(readFileSync(realBlueprintPath, "utf8")) as unknown,
);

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
    const { committeeVerifier, seed } = makeCommittee({
      policyId: "11".repeat(28),
    });
    const account = generateEmulatorAccount({ lovelace: 1_000_000_000_000n });
    const emulator = new Emulator([account], EMULATOR_PROTOCOL_PARAMETERS);
    const lucid = await Lucid(emulator, "Preprod");
    lucid.selectWallet.fromSeed(account.seedPhrase);

    const {
      commitment,
      signatures,
      proof,
      daParamsUtxo,
      backedPoolUtxo,
      underBackedPoolUtxo,
      verifierRewardAddress,
    } = await seed(lucid, true);
    const first = commitment("22".repeat(28));
    const second = commitment("33".repeat(28));
    const upper = emulator.now() + 60_000;
    const blockTime = BigInt(upper - 1);
    const withdraw = (
      proofs: readonly DaCommitProof[],
      pool = backedPoolUtxo,
    ) =>
      lucid
        .newTx()
        .validTo(upper)
        .readFrom([daParamsUtxo, pool])
        .withdraw(verifierRewardAddress, 0n, daVerifierWithdrawal(proofs))
        .attach.Script(committeeVerifier.withdrawalScript)
        .complete({ localUPLCEval: true });

    const quorum = await signatures(first, blockTime);
    const validProof = proof(first, quorum);
    expect(validProof.daCommitment.toString("hex")).toBe(
      daAvailabilityCommitmentHash(first),
    );
    const validWithdrawTx = await withdraw([
      validProof,
      proof(second, await signatures(second, blockTime)),
    ]);
    await lucid.awaitTx(
      await (await validWithdrawTx.sign.withWallet().complete()).submit(),
    );

    const refused = /failed script execution Withdraw/iu;
    await expect(
      withdraw([proof(first, await signatures(first, blockTime, [0]))]),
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
