/**
 * `midgard-user withdraw` against a deployed emulator scene and a stub node
 * serving the L2 output: the node checks on first contact, the landed order,
 * and a rerun that needs no node.
 */
import { existsSync } from "node:fs";
import { join } from "node:path";

import { deriveBridgedL1PolicyId } from "@al-ft/midgard-core/bridged-assets";
import {
  encodeMidgardAddressText,
  midgardAddressFromText,
  protectMidgardAddress,
} from "@al-ft/midgard-core/codec";
import * as SDK from "@al-ft/midgard-sdk/core";
import { CML, Data } from "@lucid-evolution/lucid";
import { beforeAll, describe, expect, it } from "vitest";

import { type UserNode } from "../src/node.js";
import { recordDirectory } from "../src/record-store.js";
import {
  jsonFile,
  printedOutcome,
  SCENE_TIMEOUT_MS,
  setupUserCliHarness,
  stubNode,
  tempDirectory,
  type UserCliHarness,
} from "./support/user-cli.js";

const TEST_TIMEOUT_MS = 180_000;

let harness: UserCliHarness;
let outRefCounter = 0;

/** A fresh L2 output reference per case, so record ids never collide. */
const nextOutRef = () => {
  outRefCounter += 1;
  return `${outRefCounter.toString(16).padStart(2, "0").repeat(32)}#0`;
};

const selectionArgs = (submissionId: string, ...modeFlags: string[]) => [
  "withdraw",
  "--submission-id",
  submissionId,
  ...modeFlags,
  "--l1-address",
  harness.scene.user.address,
  "--node-endpoint",
  "http://127.0.0.1:9/unused",
  "--json",
];

const withdrawArgs = (submissionId: string, l2OutRef: string) =>
  selectionArgs(submissionId, "--l2-out-ref", l2OutRef);

const ownOutput = (address?: string) => ({
  address: address ?? harness.scene.user.address,
  assets: { lovelace: 5_000_000n },
});

beforeAll(async () => {
  harness = await setupUserCliHarness();
}, SCENE_TIMEOUT_MS);

describe("midgard-user withdraw", () => {
  it(
    "lands a withdrawal of a committed output, and a rerun needs no node",
    async () => {
      const root = tempDirectory("withdraw");
      const l2OutRef = nextOutRef();
      const node = stubNode(harness.hubOraclePolicyId, ownOutput());
      const result = await harness.run(withdrawArgs("w1", l2OutRef), {
        recordDir: root,
        overrides: { connectNode: async () => node },
      });
      expect(result.stderr).not.toContain("midgard-user:");
      expect(result.code).toBe(0);
      const outcome = printedOutcome(result.stdout);
      expect(outcome).toMatchObject({ kind: "Withdrawal", attempts: 1 });
      expect(
        (await harness.scene.lucid.transactionStatus(outcome.admissionTxHash))
          .status,
      ).toBe("confirmed");

      const unreachable: UserNode = {
        hubOraclePolicyId: async () => {
          throw new Error("the node was contacted");
        },
        utxoByOutRef: async () => {
          throw new Error("the node was contacted");
        },
        utxosAt: async () => {
          throw new Error("the node was contacted");
        },
        txStatus: async () => {
          throw new Error("the node was contacted");
        },
      };
      const rerun = await harness.run(withdrawArgs("w1", l2OutRef), {
        recordDir: root,
        overrides: { connectNode: async () => unreachable },
      });
      expect(rerun.stderr).not.toContain("midgard-user:");
      expect(rerun.code).toBe(0);
      expect(printedOutcome(rerun.stdout).admissionTxHash).toBe(
        outcome.admissionTxHash,
      );
    },
    TEST_TIMEOUT_MS,
  );

  it(
    "lands a withdrawal of a protected-address deposit output (no producing L2 tx)",
    async () => {
      const protectedAddress = encodeMidgardAddressText(
        protectMidgardAddress(
          midgardAddressFromText(harness.scene.user.address),
        ),
      );
      const result = await harness.run(withdrawArgs("w2", nextOutRef()), {
        recordDir: tempDirectory("withdraw-protected"),
        overrides: {
          connectNode: async () =>
            stubNode(
              harness.hubOraclePolicyId,
              ownOutput(protectedAddress),
              "not_found",
            ),
        },
      });
      expect(result.stderr).not.toContain("midgard-user:");
      expect(result.code).toBe(0);
    },
    TEST_TIMEOUT_MS,
  );

  it(
    "withdraws every committed output at the wallet's address with --all",
    async () => {
      const [first, second, uncommitted] = [
        nextOutRef(),
        nextOutRef(),
        nextOutRef(),
      ];
      const node: UserNode = {
        ...stubNode(harness.hubOraclePolicyId, ownOutput()),
        utxosAt: async () =>
          [second, uncommitted, first].map((ref) => ({
            txHash: ref.slice(0, 64),
            outputIndex: 0,
            assets: { lovelace: 5_000_000n },
          })),
        txStatus: async (txHash) =>
          txHash === uncommitted.slice(0, 64) ? "accepted" : "committed",
      };
      const result = await harness.run(
        [
          "withdraw",
          "--submission-id",
          "all",
          "--all",
          "--l1-address",
          harness.scene.user.address,
          "--node-endpoint",
          "http://127.0.0.1:9/unused",
          "--json",
        ],
        {
          recordDir: tempDirectory("withdraw-all"),
          overrides: { connectNode: async () => node },
        },
      );
      expect(result.stderr).not.toContain("midgard-user:");
      expect(result.code).toBe(0);
      const { withdrawals } = JSON.parse(result.stdout) as {
        withdrawals: { submissionId: string; admissionTxHash: string }[];
      };
      expect(withdrawals.map(({ submissionId }) => submissionId)).toEqual([
        `all/${first}`,
        `all/${second}`,
      ]);
      for (const { admissionTxHash } of withdrawals) {
        expect(
          (await harness.scene.lucid.transactionStatus(admissionTxHash)).status,
        ).toBe("confirmed");
      }
    },
    TEST_TIMEOUT_MS,
  );

  it("refuses --all together with --l2-out-ref", async () => {
    const result = await harness.run(
      [...withdrawArgs("both", nextOutRef()), "--all"],
      {},
    );
    expect(result.code).toBe(1);
    expect(result.stderr).toContain(
      "Pass exactly one of --l2-out-ref <txHash#index>, --select-lovelace <n>, or --all.",
    );
  });

  it("refuses --all with a submission id too long to carry an out-ref", async () => {
    const result = await harness.run(
      [
        "withdraw",
        "--submission-id",
        "x".repeat(58),
        "--all",
        "--l1-address",
        harness.scene.user.address,
        "--node-endpoint",
        "http://127.0.0.1:9/unused",
      ],
      {},
    );
    expect(result.code).toBe(1);
    expect(result.stderr).toContain(
      "--submission-id must be at most 57 characters long with --all",
    );
  });

  const refusedBeforeAnyRecord = async (node: UserNode, expected: string) => {
    const root = tempDirectory("withdraw-refused");
    const result = await harness.run(withdrawArgs("refused", nextOutRef()), {
      recordDir: root,
      overrides: { connectNode: async () => node },
    });
    expect(result.code).toBe(1);
    expect(result.stderr).toContain(expected);
    expect(existsSync(join(root, harness.hubOraclePolicyId))).toBe(false);
  };

  it.each(["accepted", "pending_commit", "validating", "queued", "rejected"])(
    "refuses an output whose producing L2 tx is %s until it commits",
    async (status) => {
      await refusedBeforeAnyRecord(
        stubNode(harness.hubOraclePolicyId, ownOutput(), status),
        `is ${status}, not committed; wait for the producing tx to commit`,
      );
    },
  );

  it("refuses an output owned by another key", async () => {
    await refusedBeforeAnyRecord(
      stubNode(
        harness.hubOraclePolicyId,
        ownOutput(harness.scene.deployer.address),
      ),
      "Selected L2 UTxO is owned by",
    );
  });

  it("refuses an output owned by a script", async () => {
    const scriptAddress = CML.EnterpriseAddress.new(
      0,
      CML.Credential.new_script(CML.ScriptHash.from_hex("22".repeat(28))),
    )
      .to_address()
      .to_bech32();
    await refusedBeforeAnyRecord(
      stubNode(harness.hubOraclePolicyId, ownOutput(scriptAddress)),
      "Selected L2 UTxO must be owned by a key credential.",
    );
  });

  it("refuses a node serving another hubOraclePolicyId", async () => {
    await refusedBeforeAnyRecord(
      stubNode("ab".repeat(28), ownOutput()),
      `not this manifest's ${harness.hubOraclePolicyId}`,
    );
  });

  it("refuses an output the node does not have", async () => {
    await refusedBeforeAnyRecord(
      stubNode(harness.hubOraclePolicyId, undefined),
      "The node has no unspent L2 output",
    );
  });

  it("refuses --l2-out-ref holding an unbridged L2-native policy before writing any record", async () => {
    const l2NativePolicy = "cc".repeat(28);
    await refusedBeforeAnyRecord(
      stubNode(harness.hubOraclePolicyId, {
        address: harness.scene.user.address,
        assets: { lovelace: 5_000_000n, [`${l2NativePolicy}01`]: 1n },
      }),
      `unbridged L2-native policy ${l2NativePolicy}`,
    );
  });

  it(
    "translates bridged L2 policy IDs back to L1 policy IDs in WithdrawalBody.l2_value",
    async () => {
      const l1Policy = "aa".repeat(28);
      const l2Policy = deriveBridgedL1PolicyId(l1Policy);
      const root = tempDirectory("withdraw-bridged-token");
      const l2OutRef = nextOutRef();
      const node = stubNode(
        harness.hubOraclePolicyId,
        {
          address: harness.scene.user.address,
          assets: { lovelace: 5_000_000n, [`${l2Policy}4d47`]: 7n },
        },
        "committed",
        { [l2Policy]: l1Policy },
      );
      const result = await harness.run(withdrawArgs("w-bridged", l2OutRef), {
        recordDir: root,
        overrides: { connectNode: async () => node },
      });
      expect(result.stderr).not.toContain("midgard-user:");
      expect(result.code).toBe(0);
      const intent = jsonFile(
        join(
          recordDirectory(
            root,
            harness.hubOraclePolicyId,
            "Withdrawal",
            "w-bridged",
          ),
          "intent.json",
        ),
      ) as { intent: { l2ValueCbor: string } };
      const decoded = Data.from(intent.intent.l2ValueCbor, SDK.Value);
      expect(decoded.get(l1Policy)?.get("4d47")).toBe(7n);
      expect(decoded.has(l2Policy)).toBe(false);
    },
    TEST_TIMEOUT_MS,
  );

  it(
    "skips L2-native UTxOs and withdraws only withdrawable UTxOs with --all",
    async () => {
      const l1Policy = "bb".repeat(28);
      const l2BridgedPolicy = deriveBridgedL1PolicyId(l1Policy);
      const l2NativePolicy = "dd".repeat(28);
      const [adaRef, bridgedRef, nativeRef] = [
        nextOutRef(),
        nextOutRef(),
        nextOutRef(),
      ];
      const byRef = new Map([
        [
          adaRef,
          {
            address: harness.scene.user.address,
            assets: { lovelace: 5_000_000n },
          },
        ],
        [
          bridgedRef,
          {
            address: harness.scene.user.address,
            assets: { lovelace: 5_000_000n, [`${l2BridgedPolicy}01`]: 3n },
          },
        ],
        [
          nativeRef,
          {
            address: harness.scene.user.address,
            assets: { lovelace: 2_000_000n, [`${l2NativePolicy}01`]: 1n },
          },
        ],
      ]);
      const node: UserNode = {
        ...stubNode(harness.hubOraclePolicyId, ownOutput(), "committed", {
          [l2BridgedPolicy]: l1Policy,
        }),
        utxoByOutRef: async (outRef) =>
          byRef.get(`${outRef.txHash}#${outRef.outputIndex.toString()}`),
        utxosAt: async () =>
          [nativeRef, bridgedRef, adaRef].map((ref) => ({
            txHash: ref.slice(0, 64),
            outputIndex: 0,
            assets: byRef.get(ref)!.assets,
          })),
      };
      const result = await harness.run(selectionArgs("all-mixed", "--all"), {
        recordDir: tempDirectory("withdraw-all-mixed"),
        overrides: { connectNode: async () => node },
      });
      expect(result.stderr).not.toContain("midgard-user:");
      expect(result.code).toBe(0);
      const { withdrawals } = JSON.parse(result.stdout) as {
        withdrawals: { submissionId: string }[];
      };
      expect(withdrawals.map(({ submissionId }) => submissionId)).toEqual(
        [`all-mixed/${adaRef}`, `all-mixed/${bridgedRef}`].sort(),
      );
    },
    TEST_TIMEOUT_MS,
  );

  it(
    "resolves a bridged policy via --l1-policy when the node omits it, and refuses invalid --l1-policy hex",
    async () => {
      const l1Policy = "ee".repeat(28);
      const l2Policy = deriveBridgedL1PolicyId(l1Policy);
      const l2OutRef = nextOutRef();
      const badHex = await harness.run(
        [...withdrawArgs("bad-l1-policy", l2OutRef), "--l1-policy", "abcd"],
        {},
      );
      expect(badHex.code).toBe(1);
      expect(badHex.stderr).toContain('Invalid --l1-policy "abcd"');

      const root = tempDirectory("withdraw-manual-l1-policy");
      const node = stubNode(harness.hubOraclePolicyId, {
        address: harness.scene.user.address,
        assets: { lovelace: 5_000_000n, [`${l2Policy}01`]: 4n },
      });
      const result = await harness.run(
        [...withdrawArgs("w-manual", l2OutRef), "--l1-policy", l1Policy],
        { recordDir: root, overrides: { connectNode: async () => node } },
      );
      expect(result.code).toBe(0);
      const intent = jsonFile(
        join(
          recordDirectory(
            root,
            harness.hubOraclePolicyId,
            "Withdrawal",
            "w-manual",
          ),
          "intent.json",
        ),
      ) as { intent: { l2ValueCbor: string } };
      expect(
        Data.from(intent.intent.l2ValueCbor, SDK.Value)
          .get(l1Policy)
          ?.get("01"),
      ).toBe(4n);
    },
    TEST_TIMEOUT_MS,
  );

  it(
    "skips L2-native UTxOs for --select-lovelace and refuses --all when every UTxO is L2-native",
    async () => {
      const l2NativePolicy = "ff".repeat(28);
      const [nativeRef, adaRef] = [nextOutRef(), nextOutRef()];
      const nativeUtxo = {
        txHash: nativeRef.slice(0, 64),
        outputIndex: 0,
        assets: { lovelace: 4_000_000n, [`${l2NativePolicy}01`]: 1n },
      };
      const node: UserNode = {
        ...stubNode(harness.hubOraclePolicyId, ownOutput()),
        utxosAt: async () => [
          nativeUtxo,
          {
            txHash: adaRef.slice(0, 64),
            outputIndex: 0,
            assets: { lovelace: 6_000_000n },
          },
        ],
      };
      const selectRoot = tempDirectory("withdraw-select-skip-native");
      const selectRes = await harness.run(
        selectionArgs("sel-skip-native", "--select-lovelace", "3000000"),
        {
          recordDir: selectRoot,
          overrides: { connectNode: async () => node },
        },
      );
      expect(selectRes.code).toBe(0);
      expect(
        jsonFile(
          join(
            recordDirectory(
              selectRoot,
              harness.hubOraclePolicyId,
              "Withdrawal",
              "sel-skip-native",
            ),
            "intent.json",
          ),
        ),
      ).toMatchObject({ intent: { l2OutRef: adaRef } });

      const allNativeNode: UserNode = {
        ...stubNode(harness.hubOraclePolicyId, ownOutput()),
        utxosAt: async () => [nativeUtxo],
      };
      const allNativeRes = await harness.run(
        selectionArgs("all-native-only", "--all"),
        {
          recordDir: tempDirectory("withdraw-all-native"),
          overrides: { connectNode: async () => allNativeNode },
        },
      );
      expect(allNativeRes.code).toBe(1);
      expect(allNativeRes.stderr).toContain("hold unbridged L2-native tokens");
    },
    TEST_TIMEOUT_MS,
  );
});
