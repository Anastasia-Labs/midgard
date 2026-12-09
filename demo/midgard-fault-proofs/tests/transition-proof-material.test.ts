import { computeHash28 } from "@al-ft/midgard-core";
import {
  aikenSerialisedPlutusDataCborPreservingMapOrder as serialise,
  compactPlutusDataCarriageCbor,
  plutusConstrFieldCbor,
  replacePlutusConstrFieldCbor,
} from "@al-ft/midgard-core/plutus-data-cbor";
import * as SDK from "@al-ft/midgard-sdk/core";
import type * as SDKDa from "@al-ft/midgard-sdk/da";
import * as SDKFraudProof from "@al-ft/midgard-sdk/fraud-proof";
import { Data } from "@lucid-evolution/lucid";
import { beforeAll, describe, expect, it } from "vitest";

import { buildCountedRoot } from "../src/transition-trace/phas.js";
import { transitionTraceProofChunks } from "../src/transition-trace/proof-carriage.js";
import {
  makeTransitionProofMaterial,
  readTransitionProof,
  transitionProofHistorySource,
} from "../src/transition-trace/proof-material.js";
import { reconstructDaPayload } from "../src/transition-trace/reconstruct.reconstruct-da-payload.js";
import {
  leafMembershipProof,
  membershipProof,
} from "../src/transition-trace/witnesses.build-source-membership-proof.js";
import {
  buildCanonicalBlockFixture,
  reencodeFixturePayload,
} from "./helpers/canonical-block-evidence-fixture.js";

const id = { transactionId: "11".repeat(32), outputIndex: 0n };
const address: SDK.AddressData = {
  paymentCredential: { PublicKeyCredential: ["22".repeat(28)] },
  stakeCredential: null,
};
const rawDatum = "a3020a010b020c";
let reconstruction: Awaited<ReturnType<typeof reconstructDaPayload>>;
let deposit: SDK.DepositSourceLeafMembershipProof;
let withdrawal: SDK.WithdrawalSourceMembershipProof;
let cases: {
  name: string;
  fault: SDKFraudProof.TransitionFault;
  path: number[];
  raw: string;
  /** The proof field's own CBOR: the raw leaf, or a deposit's leaf bytes. */
  field: string;
}[];

beforeAll(async () => {
  const base = await buildCanonicalBlockFixture({ transactions: [] });
  const rawDeposit = serialise(
    replacePlutusConstrFieldCbor(
      Data.to(
        { l2_address: address, l2_network_id: 0n, l2_datum: 42n },
        SDK.DepositInfo,
      ),
      [2, 0],
      rawDatum,
    ),
  );
  const rawWithdrawal = serialise(
    replacePlutusConstrFieldCbor(
      Data.to(
        {
          body: {
            l2_outref: id,
            l2_owner: "22".repeat(28),
            l2_value: new Map([["", new Map([["", 5_000_000n]])]]),
            l1_address: address,
            l1_datum: { InlineDatum: { data: 42n } },
          },
          signature: ["33".repeat(32), "44".repeat(64)],
          validity: "WithdrawalIsValid",
        },
        SDK.WithdrawalInfo,
      ),
      [0, 4, 0],
      rawDatum,
    ),
  );
  const entries = (raw: string): SDKDa.DaPayloadEntry[] => [
    [Data.to(id, SDK.OutputReference), raw],
  ];
  const root = (domain: SDK.RootDomain, raw: string) =>
    buildCountedRoot(
      domain,
      entries(raw).map(([key, value]) => ({
        key: Buffer.from(key, "hex"),
        value: Buffer.from(value, "hex"),
      })),
    );
  const deposits = await root(SDK.ROOT_DOMAINS.deposits, rawDeposit);
  const withdrawals = await root(SDK.ROOT_DOMAINS.withdrawals, rawWithdrawal);
  const eventKeys: SDK.EventKey[] = [
    { WithdrawalEventKey: { withdrawal_id: id } },
    { DepositEventKey: { deposit_id: id } },
  ];
  const event_to_step: SDKDa.DaPayloadEntry[] = eventKeys.map((key, index) => [
    Data.to(key, SDK.EventKey),
    Data.to(
      {
        step_index: BigInt(index),
        phase: index === 0 ? "Withdrawal" : "Deposit",
      },
      SDK.EventToStepValue,
    ),
  ]);
  event_to_step.sort(([a], [b]) => a.localeCompare(b));
  const transition_trace: SDKDa.DaPayloadEntry[] = eventKeys.map(
    (key, index) => [
      Data.to(BigInt(index)),
      Data.to(
        {
          schema_version: 1n,
          step_index: BigInt(index),
          event_key: key,
          phase: index === 0 ? "Withdrawal" : "Deposit",
          pre_utxos_root: base.header.utxosRoot,
          post_utxos_root: base.header.utxosRoot,
          pre_fees_collected: 0n,
          post_fees_collected: 0n,
        },
        SDK.TransitionStep,
      ),
    ],
  );
  const commitment = async (
    domain: SDK.RootDomain,
    values: SDKDa.DaPayloadEntry[],
  ) =>
    (
      await buildCountedRoot(
        domain,
        values.map(([key, value]) => ({
          key: Buffer.from(key, "hex"),
          value: Buffer.from(value, "hex"),
        })),
      )
    ).root;
  const counts = {
    ...base.payload.block_body.counts,
    depositCount: 1n,
    withdrawalCount: 1n,
    totalEventCount: 2n,
    transitionStepCount: 2n,
  };
  const header = {
    ...base.header,
    ...counts,
    depositsRoot: deposits.root,
    withdrawalsRoot: withdrawals.root,
    eventToStepRoot: await commitment(
      SDK.ROOT_DOMAINS.eventToStep,
      event_to_step,
    ),
    transitionTraceRoot: await commitment(
      SDK.ROOT_DOMAINS.transitionTrace,
      transition_trace,
    ),
  };
  const headerHash = computeHash28(SDK.encodeHeaderCbor(header)).toString(
    "hex",
  );
  const payload: SDKDa.DaPayload = {
    ...base.payload,
    block_body: {
      ...base.payload.block_body,
      header,
      header_hash: headerHash,
      counts,
      event_to_step,
      transition_trace,
      deposits: entries(rawDeposit),
      withdrawals: entries(rawWithdrawal),
    },
  };
  reconstruction = await reconstructDaPayload({
    payloadEnvelopeCbor: await reencodeFixturePayload(payload),
    expectedHeaderHash: headerHash,
    committedHeader: header,
  });
  deposit = await leafMembershipProof({
    root: reconstruction.rootData.deposits,
    entry: reconstruction.deposits[0]!,
  });
  withdrawal = await membershipProof({
    root: reconstruction.rootData.withdrawals,
    entry: reconstruction.withdrawals[0]!,
  });
  // These are serialization cases, not valid fault claims: source membership
  // is genuine; unrelated trace/mutation witnesses are schema-valid placeholders.
  const trace: SDK.IndexedTraceProof = {
    domain: SDK.ROOT_DOMAINS.transitionTrace,
    root: SDK.EMPTY_MERKLE_TREE_ROOT,
    phas_root: SDK.EMPTY_MERKLE_TREE_ROOT,
    count: 0n,
    key: 0n,
    value: {
      schema_version: 1n,
      step_index: 0n,
      event_key: { DepositEventKey: { deposit_id: id } },
      phase: "Deposit",
      pre_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
      post_utxos_root: SDK.EMPTY_MERKLE_TREE_ROOT,
      pre_fees_collected: 0n,
      post_fees_collected: 0n,
    },
    proof: [],
  };
  const eventToStep: SDK.EventToStepMembershipProof = {
    domain: SDK.ROOT_DOMAINS.eventToStep,
    root: SDK.EMPTY_MERKLE_TREE_ROOT,
    phas_root: SDK.EMPTY_MERKLE_TREE_ROOT,
    count: 0n,
    key: trace.value.event_key,
    value: { step_index: 0n, phase: "Deposit" },
    proof: [],
  };
  const shared = { trace_proof: trace, event_to_step: eventToStep };
  cases = [
    {
      name: "deposit transition",
      fault: {
        InvalidOneStepTransition: {
          witness: {
            ValidDepositTransition: {
              ...shared,
              source_membership: deposit,
              projected_utxo: {
                key: "",
                value: "",
                insert_proof: [],
              },
            },
          },
        },
      },
      path: [2, 0, 2, 5],
      raw: rawDeposit,
      field: Data.to(rawDeposit),
    },
    {
      name: "valid withdrawal transition",
      fault: {
        InvalidOneStepTransition: {
          witness: {
            ValidWithdrawalTransition: {
              ...shared,
              source_membership: withdrawal,
              spent_utxo: {
                key: "",
                value: "",
                opening: "",
                delete_proof: [],
              },
            },
          },
        },
      },
      path: [2, 0, 2, 5],
      raw: rawWithdrawal,
      field: rawWithdrawal,
    },
    {
      name: "invalid withdrawal noop",
      fault: {
        InvalidOneStepTransition: {
          witness: {
            InvalidWithdrawalNoOpTransition: {
              ...shared,
              source_membership: withdrawal,
            },
          },
        },
      },
      path: [2, 0, 2, 5],
      raw: rawWithdrawal,
      field: rawWithdrawal,
    },
  ];
  for (const [kind, member, raw] of [
    ["Deposit", deposit, rawDeposit],
    ["Withdrawal", withdrawal, rawWithdrawal],
  ] as const) {
    const window: SDKFraudProof.OutOfWindowSourceEventWitness =
      kind === "Deposit"
        ? {
            OutOfWindowDeposit: {
              source_membership: member as SDK.DepositSourceLeafMembershipProof,
            },
          }
        : {
            OutOfWindowWithdrawal: {
              source_membership: member as SDK.WithdrawalSourceMembershipProof,
            },
          };
    cases.push({
      name: `${kind} window`,
      fault: { OutOfWindowSourceEvent: { witness: window } },
      path: [2, 0, 0, 5],
      raw,
      field: kind === "Deposit" ? Data.to(raw) : raw,
    });
  }
});

describe("transition raw proof material", () => {
  it("retains all five full-leaf history source branches across decoding, JSON and compact carriage", () => {
    expect(cases).toHaveLength(5);
    for (const item of cases) {
      const proof = SDKFraudProof.makeTransitionFaultProof({
        challengedHeaderHash: reconstruction.headerHash,
        header: reconstruction.header,
        fault: item.fault,
      });
      const material = makeTransitionProofMaterial(reconstruction, proof);
      expect(
        plutusConstrFieldCbor(material.proofCbor, item.path),
        item.name,
      ).toBe(item.field);
      expect(transitionProofHistorySource(material)?.valueCbor, item.name).toBe(
        item.raw,
      );
      expect(serialise(material.proofCbor), item.name).toBe(material.proofCbor);
      const persisted = JSON.parse(JSON.stringify(material)) as typeof material;
      const chunks = transitionTraceProofChunks(persisted);
      expect(chunks.chunks.join(""), item.name).toBe(
        compactPlutusDataCarriageCbor(material.proofCbor),
      );
      expect(
        serialise(plutusConstrFieldCbor(chunks.chunks.join(""), item.path)),
        item.name,
      ).toBe(item.field);
      // A deposit proof carries the committed leaf as bytes, so its typed
      // encoding is the material; a withdrawal's typed view still collapses it.
      const typedHash = transitionTraceProofChunks(
        readTransitionProof(material),
      ).hash;
      if (item.field === item.raw)
        expect(typedHash, item.name).not.toBe(chunks.hash);
      else expect(typedHash, item.name).toBe(chunks.hash);
      const detached = readTransitionProof(material);
      detached.header.endTime += 1n;
      expect(transitionTraceProofChunks(material)).toEqual(chunks);
    }
  });

  it("refuses an altered raw leaf even when its collapsed typed view agrees", () => {
    const proof = SDKFraudProof.makeTransitionFaultProof({
      challengedHeaderHash: reconstruction.headerHash,
      header: reconstruction.header,
      fault: cases[0]!.fault,
    });
    const entry = reconstruction.deposits[0]!;
    const valueBytes = Buffer.from(
      replacePlutusConstrFieldCbor(
        entry.valueBytes.toString("hex"),
        [2, 0],
        "a3010b020a020c",
      ),
      "hex",
    );
    expect(Data.from(valueBytes.toString("hex"), SDK.DepositInfo)).toEqual(
      entry.value,
    );
    const altered = { ...reconstruction, deposits: [{ ...entry, valueBytes }] };
    // The carried leaf bytes differ from the altered committed leaf.
    expect(() => makeTransitionProofMaterial(altered, proof)).toThrow(
      /raw leaf/,
    );
    const changed = structuredClone(proof);
    if (
      !("InvalidOneStepTransition" in changed.fault) ||
      !(
        "ValidDepositTransition" in
        changed.fault.InvalidOneStepTransition.witness
      )
    )
      throw new Error("Missing deposit fixture");
    const witness =
      changed.fault.InvalidOneStepTransition.witness.ValidDepositTransition;
    // Carrying the altered leaf itself reaches the membership check.
    const carried = {
      ...changed,
      fault: {
        InvalidOneStepTransition: {
          witness: {
            ValidDepositTransition: {
              ...witness,
              source_membership: {
                ...witness.source_membership,
                value: valueBytes.toString("hex"),
              },
            },
          },
        },
      },
    };
    expect(() => makeTransitionProofMaterial(altered, carried)).toThrow(
      /membership/,
    );
    const changedCount = {
      ...changed,
      fault: {
        InvalidOneStepTransition: {
          witness: {
            ValidDepositTransition: {
              ...witness,
              source_membership: {
                ...witness.source_membership,
                count: witness.source_membership.count + 1n,
              },
            },
          },
        },
      },
    };
    expect(() =>
      makeTransitionProofMaterial(reconstruction, changedCount),
    ).toThrow(/counted root/);
  });
});
