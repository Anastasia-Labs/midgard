import * as SDK from "@al-ft/midgard-sdk/core";
import {
  hashBlockHeader,
  ROOT_DOMAINS,
  TransitionStep,
} from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import { type DaPayloadEntry } from "@al-ft/midgard-sdk/da";
import {
  type DaBlock,
  daBlockEnvelope,
} from "@al-ft/midgard-sdk/test-support/da-block-bytes";
import { buildCanonicalMidgardLedgerEntryOutputMaterial } from "@al-ft/midgard-validation/ledger-output-descriptor";
import { Data } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  buildCountedRoot,
  keyValuePhasRootWithCount,
} from "../../src/transition-trace/phas.js";
import { recordFixtureLedger } from "./fixture-ledger.js";
import { buildDecodingBlockFixture } from "./native-script-decoding-emulator.build-decoding-block-fixture.js";

/** Commits existing small validation fixtures into the same DA/header boundary as classification. */
export const buildRetainedValidationBlockFixture = async ({
  subject,
  priorLedgerRoot,
  blockEndTimeMs,
  blockStartTimeMs = blockEndTimeMs - 60_000,
  blockSlot = 100n,
  minFeeA = 0n,
  minFeeB = 0n,
  operatorVkey = "b1".repeat(28),
  prevHeaderHash,
  postLedgerEntries,
}: {
  readonly subject: Parameters<typeof buildDecodingBlockFixture>[0]["subject"];
  readonly priorLedgerRoot: string;
  readonly blockEndTimeMs: number;
  readonly blockStartTimeMs?: number;
  readonly blockSlot?: bigint;
  readonly minFeeA?: bigint;
  readonly minFeeB?: bigint;
  readonly operatorVkey?: string;
  readonly prevHeaderHash?: string;
  readonly postLedgerEntries?: readonly { outRef: Buffer; output: Buffer }[];
}) => {
  const base = await buildDecodingBlockFixture({
    subject,
    priorLedgerRoot,
    operatorVkey,
    startTime: BigInt(blockStartTimeMs),
  });
  const postLedger =
    postLedgerEntries === undefined
      ? undefined
      : await keyValuePhasRootWithCount(
          postLedgerEntries.map(({ outRef, output }) => ({
            key: outRef,
            value: buildCanonicalMidgardLedgerEntryOutputMaterial({
              outRef,
              outputCbor: output,
            }).descriptorCbor,
          })),
        );
  const transitionEntries = base.reconstruction.transitionTrace.map(
    (entry) => ({
      key: entry.keyBytes,
      value: Buffer.from(
        Data.to(
          {
            ...entry.value,
            ...(postLedger === undefined
              ? {}
              : { post_utxos_root: postLedger.root }),
          },
          TransitionStep,
        ),
        "hex",
      ),
    }),
  );
  const transitionRoot = await buildCountedRoot(
    ROOT_DOMAINS.transitionTrace,
    transitionEntries,
  );
  const header = {
    ...base.header,
    endTime: BigInt(blockEndTimeMs),
    blockSlot,
    prevUtxosRoot: priorLedgerRoot,
    ...(prevHeaderHash === undefined ? {} : { prevHeaderHash }),
    // The header pins the validation-trace pair to the empty tree.
    validationTracesRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
    validationTraceCount: 0n,
    transitionTraceRoot: transitionRoot.root,
    ...(postLedger === undefined ? {} : { utxosRoot: postLedger.root }),
  };
  if (postLedger !== undefined && postLedgerEntries !== undefined)
    recordFixtureLedger(
      postLedger.root,
      postLedgerEntries.map(({ outRef, output }) => ({
        key: outRef,
        value: output,
      })),
    );
  const headerHash = await Effect.runPromise(hashBlockHeader(header));
  const entries = (
    values: readonly { key: Buffer; value: Buffer }[],
  ): DaPayloadEntry[] =>
    [...values]
      .sort((a, b) => Buffer.compare(a.key, b.key))
      .map(({ key, value }) => [key.toString("hex"), value.toString("hex")]);
  const block: DaBlock = {
    ...base.block,
    header,
    transitionTrace: entries(transitionEntries),
  };
  const payloadEnvelopeCbor = await daBlockEnvelope(block);
  return {
    block,
    header,
    headerHash,
    protocolFees: { minFeeA, minFeeB },
    payloadEnvelopeCbor,
    view: await SDKDa.decodeDaBlockView(payloadEnvelopeCbor),
  };
};

export type RetainedPlutusFixtureOptions = Readonly<{
  sourceKind?: "normal" | "forced";
  /** The disputed transaction's native validity interval, in slots. */
  validityInterval?: Readonly<{ start: bigint; end: bigint }>;
  /** Carry the program as the created output's reference script. */
  outputReferenceScript?: boolean;
  /** Further field-6 items after the program's own witness. */
  extraScriptWitnesses?: readonly Buffer[];
}>;
