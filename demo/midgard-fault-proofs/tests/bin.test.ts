import { mkdtempSync, readFileSync, symlinkSync, writeFileSync } from "node:fs";
import { tmpdir } from "node:os";
import { join, resolve } from "node:path";
import { pathToFileURL } from "node:url";

import { wrapDaPayload } from "@al-ft/midgard-core/da-payload-envelope";
import * as SDK from "@al-ft/midgard-sdk";
import { Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";
import { describe, expect, it, vi } from "vitest";

import {
  buildRemoveFraudulentBlockCliConfig,
  isCliEntrypoint,
  main,
  parseArgs,
} from "../src/bin.js";

const makeEmptyTransitionTraceEnvelope = async () => {
  const counts = {
    withdrawalCount: 0n,
    forcedTransactionCount: 0n,
    l2TransactionCount: 0n,
    depositCount: 0n,
    totalEventCount: 0n,
    transitionStepCount: 0n,
    validationTraceCount: 0n,
  };
  const header: SDK.Header = {
    prevUtxosRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    utxosRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    withdrawalsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    forcedTransactionsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    transactionsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    depositsRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    transitionTraceRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    eventToStepRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    validationTracesRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    ...counts,
    startTime: 10n,
    endTime: 20n,
    blockSlot: 0n,
    expectedNetworkId: 0n,
    minFeeA: 0n,
    minFeeB: 0n,
    prevHeaderHash: "11".repeat(28),
    operatorVkey: "22".repeat(28),
    protocolVersion: 1n,
  };
  const headerHash = await Effect.runPromise(SDK.hashBlockHeader(header));
  const payload: SDK.DaPayload = {
    version: SDK.DA_PAYLOAD_VERSION,
    block_body: {
      header_hash: headerHash,
      header,
      withdrawals: [],
      forced_transactions: [],
      transactions: [],
      transaction_preimages: [],
      forced_transaction_preimages: [],
      deposits: [],
      transition_trace: [],
      event_to_step: [],
      validation_traces: [],
      validation_trace_witnesses: [],
      counts,
    },
  };
  return {
    header,
    headerHash,
    envelope: await wrapDaPayload(SDK.encodeDaPayload(payload), {
      mode: "identity",
    }),
  };
};

describe("fault-proof CLI argument parsing", () => {
  it("parses transition-trace prepare and repeatable submit reference inputs", () => {
    const prepared = parseArgs([
      "node",
      "midgard-fault-proofs",
      "prepare-transition-trace",
      "--da-payload-envelope",
      "payload.cbor.json",
      "--header-hash",
      "33".repeat(28),
      "--output-dir",
      "proofs",
    ]);
    expect(prepared).toMatchObject({
      command: "prepare-transition-trace",
      daPayloadEnvelopePath: "payload.cbor.json",
      headerHash: "33".repeat(28),
      outputDir: "proofs",
    });

    const submitted = parseArgs([
      "node",
      "midgard-fault-proofs",
      "submit-transition-trace-proof",
      "--transition-fault-proof",
      "proof.cbor",
      "--reference-input",
      `${"44".repeat(32)}#0`,
      "--reference-input",
      `${"55".repeat(32)}#1`,
    ]);
    expect(submitted).toMatchObject({
      command: "submit-transition-trace-proof",
      transitionFaultProofPath: "proof.cbor",
      referenceInputOutRefs: [`${"44".repeat(32)}#0`, `${"55".repeat(32)}#1`],
    });
  });

  it("dispatches authenticated transition-trace preparation", async () => {
    const fixture = await makeEmptyTransitionTraceEnvelope();
    const tempDir = mkdtempSync(join(tmpdir(), "transition-trace-bin-"));
    const envelopePath = join(tempDir, "payload.cbor.json");
    const outputDir = join(tempDir, "proofs");
    writeFileSync(
      envelopePath,
      JSON.stringify({ cborHex: fixture.envelope.toString("hex") }),
    );
    const previousArgv = process.argv;
    const stdout = vi
      .spyOn(process.stdout, "write")
      .mockImplementation(() => true);
    process.argv = [
      "node",
      "midgard-fault-proofs",
      "prepare-transition-trace",
      "--da-payload-envelope",
      envelopePath,
      "--header-hash",
      fixture.headerHash,
      "--output-dir",
      outputDir,
    ];
    try {
      await expect(main()).resolves.toBeUndefined();
    } finally {
      process.argv = previousArgv;
      stdout.mockRestore();
    }

    const plan = JSON.parse(
      readFileSync(join(outputDir, "plan.json"), "utf8"),
    ) as {
      readonly headerHash: string;
      readonly proofCount: number;
      readonly detections: readonly unknown[];
      readonly guidance: readonly unknown[];
    };
    expect(plan).toMatchObject({
      headerHash: fixture.headerHash,
      proofCount: 0,
      detections: [],
    });
    expect(plan.guidance).toHaveLength(3);
  });

  it("dispatches transition-trace submission through the admission gate", async () => {
    const previousArgv = process.argv;
    process.argv = [
      "node",
      "midgard-fault-proofs",
      "submit-transition-trace-proof",
      "--blueprint",
      "must-not-be-read-blueprint.json",
      "--deployment-info",
      "must-not-be-read-deployment.json",
      "--thread-out-ref",
      `${"77".repeat(32)}#0`,
    ];
    try {
      await expect(main()).rejects.toThrow(
        "Missing required --transition-fault-proof",
      );
    } finally {
      process.argv = previousArgv;
    }
  });

  it("strictly decodes transition proofs and rejects duplicate live reference inputs before provider construction", async () => {
    const fixture = await makeEmptyTransitionTraceEnvelope();
    const tempDir = mkdtempSync(join(tmpdir(), "transition-trace-submit-bin-"));
    const proofPath = join(tempDir, "proof.cbor");
    writeFileSync(
      proofPath,
      Data.to(
        SDK.makeTransitionFaultProof({
          challengedHeaderHash: fixture.headerHash,
          header: fixture.header,
          fault: SDK.countFault("HeaderTotalCountMismatch"),
        }),
        SDK.TransitionFaultProof,
      ),
    );
    const duplicateReferenceInput = `${"88".repeat(32)}#0`;
    const previousArgv = process.argv;
    process.argv = [
      "node",
      "midgard-fault-proofs",
      "submit-transition-trace-proof",
      "--blueprint",
      "must-not-be-read-blueprint.json",
      "--deployment-info",
      "must-not-be-read-deployment.json",
      "--thread-out-ref",
      `${"77".repeat(32)}#0`,
      "--transition-fault-proof",
      proofPath,
      "--reference-input",
      duplicateReferenceInput,
      "--reference-input",
      duplicateReferenceInput,
    ];
    try {
      await expect(main()).rejects.toThrow(
        "--reference-input values must be unique",
      );
    } finally {
      process.argv = previousArgv;
    }
  });

  it("rejects an unknown argument", () => {
    expect(() =>
      parseArgs([
        "node",
        "midgard-fault-proofs",
        "inspect-contracts",
        "--header-hash",
        "11".repeat(28),
        "--not-a-flag",
      ]),
    ).toThrow("Unknown argument: --not-a-flag");
  });

  it("maps remove-fraudulent-block flags into submission config", () => {
    const parsed = parseArgs([
      "node",
      "midgard-fault-proofs",
      "remove-fraudulent-block",
      "--blueprint",
      "plutus.json",
      "--deployment-info",
      "deployment.json",
      "--fraudulent-header-hash",
      "11".repeat(28),
      "--network",
      "Preprod",
      "--provider",
      "Kupmios",
      "--kupo-url",
      "http://kupo.test",
      "--ogmios-url",
      "ws://ogmios.test",
      "--wallet-seed-phrase-env",
      "PROVER_WALLET",
      "--fraud-category",
      "invalidRange",
      "--no-await-confirmation",
    ]);

    expect(parsed.command).toBe("remove-fraudulent-block");
    const config = buildRemoveFraudulentBlockCliConfig(parsed);
    expect(config).toMatchObject({
      blueprintPath: "plutus.json",
      deploymentInfoPath: "deployment.json",
      fraudulentHeaderHash: "11".repeat(28),
      network: "Preprod",
      provider: "Kupmios",
      kupoUrl: "http://kupo.test",
      ogmiosUrl: "ws://ogmios.test",
      walletSeedPhraseEnv: "PROVER_WALLET",
      fraudCategory: "invalidRange",
      awaitConfirmation: false,
    });
  });

  it("parses the submit-init subject", () => {
    const init = parseArgs([
      "node",
      "midgard-fault-proofs",
      "submit-init",
      "--blueprint",
      "plutus.json",
      "--deployment-info",
      "deployment.json",
      "--fraudulent-block-out-ref",
      `${"55".repeat(32)}#0`,
      "--fraud-category",
      "invalidRange",
    ]);

    expect(init).toMatchObject({
      command: "submit-init",
      blueprintPath: "plutus.json",
      deploymentInfoPath: "deployment.json",
      fraudulentBlockOutRef: `${"55".repeat(32)}#0`,
      fraudCategory: "invalidRange",
    });
  });

  it("refuses an uncatalogued category", () => {
    expect(() =>
      parseArgs([
        "node",
        "midgard-fault-proofs",
        "submit-init",
        "--fraud-category",
        "invalid-range",
      ]),
    ).toThrow("--fraud-category must be one of");
  });

  it("parses the four input-no-idx submit verbs and their preimage inputs", () => {
    const base = ["node", "midgard-fault-proofs"];
    const step01 = parseArgs([
      ...base,
      "submit-input-no-idx-step-01",
      "--blueprint",
      "plutus.json",
      "--deployment-info",
      "deployment.json",
      "--thread-out-ref",
      `${"aa".repeat(32)}#0`,
      "--state-queue-block-out-ref",
      `${"bb".repeat(32)}#1`,
      "--tx-inclusion",
      "bad-tx-inclusion.json",
    ]);
    expect(step01.command).toBe("submit-input-no-idx-step-01");
    expect(step01.txInclusionPath).toBe("bad-tx-inclusion.json");

    const step02 = parseArgs([
      ...base,
      "submit-input-no-idx-step-02",
      "--thread-out-ref",
      `${"aa".repeat(32)}#0`,
      "--inputs-preimage",
      "inputs-preimage.json",
    ]);
    expect(step02.command).toBe("submit-input-no-idx-step-02");

    expect(step02.inputsPreimagePath).toBe("inputs-preimage.json");

    const step03 = parseArgs([
      ...base,
      "submit-input-no-idx-step-03",
      "--thread-out-ref",
      `${"aa".repeat(32)}#0`,
      "--state-queue-block-out-ref",
      `${"bb".repeat(32)}#1`,
      "--tx-inclusion",
      "producing-tx-inclusion.json",
    ]);
    expect(step03.command).toBe("submit-input-no-idx-step-03");
    expect(step03.txInclusionPath).toBe("producing-tx-inclusion.json");

    const step04 = parseArgs([
      ...base,
      "submit-input-no-idx-step-04",
      "--thread-out-ref",
      `${"aa".repeat(32)}#0`,
      "--outputs-preimage",
      "outputs-preimage.json",
    ]);
    expect(step04.command).toBe("submit-input-no-idx-step-04");
    expect(step04.outputsPreimagePath).toBe("outputs-preimage.json");
  });

  it("requires the remove-fraudulent-block header hash before building config", () => {
    const parsed = parseArgs([
      "node",
      "midgard-fault-proofs",
      "remove-fraudulent-block",
      "--blueprint",
      "plutus.json",
      "--deployment-info",
      "deployment.json",
    ]);

    expect(() => buildRemoveFraudulentBlockCliConfig(parsed)).toThrow(
      "Missing required --fraudulent-header-hash",
    );
  });

  it("detects package-manager bin symlinks as CLI entrypoints", () => {
    const tempDir = mkdtempSync(join(tmpdir(), "midgard-fault-proofs-bin-"));
    const target = join(tempDir, "bin.js");
    const symlink = join(tempDir, "midgard-fault-proofs");
    const unrelated = join(tempDir, "unrelated.js");
    writeFileSync(target, "#!/usr/bin/env node\n");
    writeFileSync(unrelated, "#!/usr/bin/env node\n");
    symlinkSync(target, symlink);

    expect(
      isCliEntrypoint({
        moduleUrl: pathToFileURL(target).href,
        argvPath: symlink,
      }),
    ).toBe(true);
    expect(
      isCliEntrypoint({
        moduleUrl: pathToFileURL(target).href,
        argvPath: resolve(unrelated),
      }),
    ).toBe(false);
    expect(
      isCliEntrypoint({
        moduleUrl: pathToFileURL(target).href,
        argvPath: undefined,
      }),
    ).toBe(false);
  });
});
