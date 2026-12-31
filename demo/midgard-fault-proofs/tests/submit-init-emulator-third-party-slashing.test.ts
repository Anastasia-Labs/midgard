import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import {
  Data,
  generateEmulatorAccount,
  Lucid,
  type TxSigned,
} from "@lucid-evolution/lucid";
import { expect, it } from "vitest";

import { resolveProverSigner } from "../src/runtime.resolve-prover-signer.js";
import { network } from "./support/emulator/blueprints.js";
import { captureEmulatorSubmission } from "./support/emulator/measurement.js";
import { expectRotatedSlashingOutcome } from "./support/expect-rotated-slashing-outcome.js";
import { preparePermissionlessSlashControl } from "./support/permissionless-slash-control.js";
import {
  commitSuccessorsBy,
  enrollSuccessor,
  liveSchedulerOf,
  retireOperator,
} from "./support/rotated-successor-operator.js";
import { buildProvedDoubleSpendFixture } from "./support/submit-init/double-spend.js";
import { expectStateQueueHeaderOrder } from "./support/submit-init/queue-assertions.js";
import { submitRemovalForFixture } from "./support/submit-init/removal.js";

it("a distinct caller prunes active and retired rotated descendants and pays the authenticated prover without their signature", async () => {
  for (const descendantStatus of ["active", "retired"] as const) {
    const fixture = await buildProvedDoubleSpendFixture({
      coherentCanonicalEvidence: true,
    }).catch((error) => {
      throw new Error(`proved fixture: ${String(error)}`);
    });
    const { contracts, emulator, funderLucid } = fixture;
    expect(
      Data.from(
        fixture.fraudProofUtxo.datum!,
        SDKFraudProof.FraudProofTokenDatum,
      ),
    ).toEqual({
      fraud_prover: fixture.proverPaymentKeyHash,
    });
    const rotated = await enrollSuccessor(
      fixture,
      fixture.fraudulentHeader.operatorVkey,
    );
    const retirement = await retireOperator(
      fixture,
      fixture.fraudulentHeader.operatorVkey,
      funderLucid,
    );
    const liveScheduler = liveSchedulerOf(fixture);
    expect(
      Data.from((await liveScheduler()).datum!, SDK.SchedulerDatum),
    ).toEqual({
      ActiveOperator: expect.objectContaining({ operator: rotated.keyHash }),
    });
    const successors = await commitSuccessorsBy(fixture, rotated, 2);
    const honest = await enrollSuccessor(fixture, rotated.keyHash);
    if (descendantStatus === "retired")
      await retireOperator(fixture, rotated.keyHash, rotated.lucid);
    const [honestNode] = await funderLucid.utxosAtWithUnit(
      contracts.activeOperators.spendingScriptAddress,
      honest.activeNodeUnit,
    );
    const queueHashes = [
      fixture.headerHash,
      ...successors.map((s) => s.successorHeaderHash),
    ];
    await expectStateQueueHeaderOrder({
      lucid: funderLucid,
      contracts,
      expectedHeaderHashes: queueHashes,
    });
    const caller = generateEmulatorAccount({ lovelace: 0n });
    const callerSigner = resolveProverSigner({
      network,
      walletSeedPhrase: caller.seedPhrase,
    });
    const callerKeyHash = callerSigner.paymentKeyHash;
    expect(callerKeyHash).not.toBe(fixture.proverPaymentKeyHash);
    const funding = await funderLucid
      .newTx()
      .pay.ToAddress(callerSigner.address, { lovelace: 2_000_000_000n })
      .pay.ToAddress(callerSigner.address, { lovelace: 1_000_000_000n })
      .complete({ localUPLCEval: true });
    await funderLucid.awaitTx(
      await (await funding.sign.withWallet().complete()).submit(),
    );
    const callerLucid = await Lucid(emulator, "Custom", {
      slotConfig: fixture.proverLucid.config().slotConfig,
    });
    callerSigner.selectWallet(callerLucid);
    expect(
      (await callerLucid.wallet().getUtxos()).reduce(
        (sum, utxo) => sum + (utxo.assets.lovelace ?? 0n),
        0n,
      ),
    ).toBe(3_000_000_000n);
    const callerFixture = {
      ...fixture,
      proverLucid: callerLucid,
      proverSigner: callerSigner,
    };
    const signed: TxSigned[] = [];
    const verifiedControlIndices: number[] = [];
    let control:
      | Awaited<ReturnType<typeof preparePermissionlessSlashControl>>
      | undefined;
    const capture = await captureEmulatorSubmission(emulator, () =>
      submitRemovalForFixture(callerFixture, {
        beforeSubmit: async (boundary) => {
          const transaction = boundary.signed;
          const removalIndex = signed.length;
          if (removalIndex === 1) {
            if (control === undefined)
              throw new Error("First slash did not reach its control");
            await control.confirm();
            control = undefined;
            verifiedControlIndices.push(0);
          }
          if (removalIndex === 0 || removalIndex === 2) {
            if (
              control !== undefined ||
              fixture.canonicalEvidence === undefined
            )
              throw new Error("Expected one isolated canonical slash control");
            control = await preparePermissionlessSlashControl({
              evidence: fixture.canonicalEvidence,
              removedHeader:
                removalIndex === 0
                  ? successors[0]!.header
                  : fixture.fraudulentHeader,
              callerLucid,
              boundary,
            });
          }
          signed.push(transaction);
        },
      }),
    );
    if (control === undefined)
      throw new Error("Real target slash authority never reached its control");
    await control.confirm();
    verifiedControlIndices.push(2);
    expect(verifiedControlIndices).toEqual([0, 2]);
    expect(
      capture.result.transactions.map(
        ({ removedOperator, slashingApproach }) => ({
          removedOperator,
          slashingApproach,
        }),
      ),
    ).toEqual([
      {
        removedOperator: rotated.keyHash,
        slashingApproach:
          descendantStatus === "active"
            ? "SlashActiveOperator"
            : "SlashRetiredOperator",
      },
      {
        removedOperator: rotated.keyHash,
        slashingApproach: "OperatorAlreadySlashed",
      },
      {
        removedOperator: fixture.fraudulentHeader.operatorVkey,
        slashingApproach: "SlashRetiredOperator",
      },
    ]);
    expect(signed).toHaveLength(3);
    for (const transaction of signed) {
      const cml = transaction.toTransaction();
      const required = cml.body().required_signers();
      const requiredKeys = Array.from(
        { length: required?.len() ?? 0 },
        (_, index) => required!.get(index).to_hex(),
      );
      expect(requiredKeys).not.toContain(fixture.proverPaymentKeyHash);
      const witnesses = cml.witness_set().vkeywitnesses();
      expect(witnesses?.len()).toBe(1);
      expect(witnesses!.get(0).vkey().hash().to_hex()).toBe(callerKeyHash);
    }
    await expectRotatedSlashingOutcome({
      fixture,
      capture,
      signed,
      honest,
      honestNode,
      rotated,
      retirement,
      liveScheduler,
    });
    const economics = SDK.getProtocolParameters(network);
    for (const index of [0, 2]) {
      const outputs = signed[index]!.toTransaction().body().outputs();
      const rewardIndex = Array.from(
        { length: outputs.len() },
        (_, i) => i,
      ).find(
        (i) => outputs.get(i).amount().coin() === economics.fraud_prover_reward,
      )!;
      const [paid] = await funderLucid.utxosByOutRef([
        {
          txHash: signed[index]!.toHash(),
          outputIndex: rewardIndex,
        },
      ]);
      expect(paid?.address).toBe(
        outputs.get(rewardIndex).address().to_bech32(),
      );
      expect(paid?.assets).toEqual({
        lovelace: economics.fraud_prover_reward,
      });
      expect(paid?.datum).toBeUndefined();
      expect(paid?.scriptRef).toBeUndefined();
    }
  }
}, 600_000);
