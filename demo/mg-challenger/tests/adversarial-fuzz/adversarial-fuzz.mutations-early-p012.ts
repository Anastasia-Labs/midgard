import {
  encodeCbor,
  encodeMidgardFieldPreimage,
  encodeMidgardSpendInputItem,
  MIDGARD_POSIX_TIME_NONE,
} from "@al-ft/midgard-core/codec";

import { createEarlyScenarioFactory } from "./adversarial-fuzz.mutations-early-helpers.js";
import {
  buildValidBodyTemplate,
  entryValue,
  feeFor,
  makeBalancedOutput,
  makeLovelaceOutput,
  makeSyntheticOutRef,
  makeValidPubkeySpendTx,
  signCustomBodyNativeTx,
  withExtraPredecessorEntries,
} from "./adversarial-fuzz.mutations-early-tx.js";
import type {
  AdversarialScenario,
  CanonicalLedgerEntry,
  SinglePartyFaultCategory,
} from "./adversarial-fuzz.types.js";
import {
  computeBlockWindow,
  makeMultiAssetOutputCbor,
  makeSignedNativeTx,
} from "./adversarial-fuzz.world-builder.js";

export const EARLY_P012_FAMILIES: readonly SinglePartyFaultCategory[] =
  Object.freeze([
    "committedFieldShape",
    "fieldPreimageLengthMismatch",
    "fieldItemWidthIllegal",
    "canonicalDecodability",
    "zeroInput",
    "inputSetUniqueness",
    "nonExistentInput",
    "nonExistentInputNoIndex",
    "noReferenceInput",
    "referenceInputNoIdx",
    "resolvedOutputNonCanonical",
    "invalidRange",
  ]);

const NON_CANONICAL_ENVELOPES: readonly Buffer[] = [
  Buffer.from([0x98, 0x00]),
  Buffer.from([0x9f, 0xff]),
  Buffer.from([0x80, 0x00]),
];

export const buildEarlyPhaseP012Scenarios = (
  baseSeed: number,
): readonly AdversarialScenario[] => {
  const {
    acceptedL2,
    forcedRejection,
    forcedRejectionPubkey,
    buildFieldPreimageLengthDirAScenario,
  } = createEarlyScenarioFactory(baseSeed, 0x1100);

  return [
    // 1. committedFieldShape (Dir A — no RejectionReason arm)
    acceptedL2(
      "committedFieldShape",
      "required-signers-wrong-stride",
      "committedFieldShape Dir A: field 4 required_signers carries 27-byte item (illegal stride)",
      (rng, world) => {
        const body = buildValidBodyTemplate(world, feeFor(world), {
          requiredSignersPreimageCbor: encodeMidgardFieldPreimage([
            rng.bytes(27),
          ]),
        });
        return {
          ...signCustomBodyNativeTx({
            body,
            signers: [world.primaryKey.privateKey],
          }),
          mutationSummary:
            "field 4 (required_signers) carries a grammatical §5.1 array with 1 item of 27 bytes (wrong stride)",
        };
      },
    ),

    // 2. fieldPreimageLengthMismatch (Dir A + Dir B)
    buildFieldPreimageLengthDirAScenario(),
    forcedRejection(
      "fieldPreimageLengthMismatch",
      "valid-forced-tx",
      "fieldPreimageLengthMismatch Dir B: valid forced tx rejected as FieldPreimageLengthMismatch",
      (rng, world) => {
        const fieldIndex = BigInt(rng.int(9));
        return {
          builtTx: makeValidPubkeySpendTx(world),
          reason: { FieldPreimageLengthMismatch: { field_index: fieldIndex } },
          mutationSummary: `valid forced tx rejected as FieldPreimageLengthMismatch(field_index=${fieldIndex.toString()})`,
        };
      },
    ),

    // 3. fieldItemWidthIllegal (Dir A + Dir B)
    acceptedL2(
      "fieldItemWidthIllegal",
      "descending-spend-inputs",
      "fieldItemWidthIllegal Dir A: two distinct valid spend inputs in strictly descending order",
      (_rng, world) => {
        const [first, second] = [
          world.pubkeyEntries[0]!,
          world.pubkeyEntries[1]!,
        ];
        const [larger, smaller] =
          Buffer.compare(first.outRef, second.outRef) > 0
            ? [first, second]
            : [second, first];
        const fee = feeFor(world);
        return {
          ...makeSignedNativeTx({
            spendInputs: [larger.outRef, smaller.outRef],
            outputs: [
              makeLovelaceOutput(
                world,
                entryValue(larger).lovelace +
                  entryValue(smaller).lovelace -
                  fee,
              ),
            ],
            fee,
            signers: [world.primaryKey.privateKey],
          }),
          mutationSummary:
            "field 0 spend_inputs lists two distinct valid predecessor UTxOs in strictly descending order",
        };
      },
    ),
    forcedRejectionPubkey(
      "fieldItemWidthIllegal",
      "valid-forced-tx",
      "fieldItemWidthIllegal Dir B: valid forced tx rejected as FieldItemWidthIllegal(0, 0)",
      { FieldItemWidthIllegal: { field_index: 0n, item_index: 0n } },
      "valid forced tx rejected as FieldItemWidthIllegal(field_index=0, item_index=0)",
    ),

    // 4. canonicalDecodability (Dir A — no RejectionReason arm)
    acceptedL2(
      "canonicalDecodability",
      "non-canonical-field-envelope",
      "canonicalDecodability Dir A: field 4 required_signers holds non-§5.1 CBOR envelope",
      (rng, world) => {
        const fee = feeFor(world);
        const badEnvelope =
          NON_CANONICAL_ENVELOPES[rng.int(NON_CANONICAL_ENVELOPES.length)]!;
        const body = buildValidBodyTemplate(world, fee, {
          requiredSignersPreimageCbor: badEnvelope,
        });
        return {
          ...signCustomBodyNativeTx({
            body,
            signers: [world.primaryKey.privateKey],
            rawEnvelope: true,
          }),
          skipReplay: true,
          feeOverride: fee,
          mutationSummary: `field 4 (required_signers) carries non-§5.1 CBOR envelope 0x${badEnvelope.toString("hex")}`,
        };
      },
    ),

    // 5. zeroInput (Dir A + Dir B)
    acceptedL2(
      "zeroInput",
      "empty-spend-inputs",
      "zeroInput Dir A: accepted L2 tx with empty spend_inputs",
      (_rng, world) => ({
        ...makeSignedNativeTx({
          spendInputs: [],
          outputs: [],
          fee: feeFor(world),
          signers: [world.primaryKey.privateKey],
        }),
        mutationSummary:
          "accepted L2 tx commits empty spend_inputs ([]) and empty outputs",
      }),
    ),
    forcedRejectionPubkey(
      "zeroInput",
      "valid-forced-tx",
      "zeroInput Dir B: valid forced tx with spend input rejected as EmptyInputs",
      "EmptyInputs",
      "valid forced tx with 1 spend input rejected as EmptyInputs",
    ),

    // 6. inputSetUniqueness (Dir A + Dir B)
    acceptedL2(
      "inputSetUniqueness",
      "duplicate-or-overlapping-inputs",
      "inputSetUniqueness Dir A: spend/reference overlap or duplicate reference inputs",
      (rng, world) => {
        const [spend, ref] = [world.pubkeyEntries[0]!, world.pubkeyEntries[1]!];
        const useOverlap = rng.int(2) === 0;
        const fee = feeFor(world);
        return {
          ...makeSignedNativeTx({
            spendInputs: [spend.outRef],
            referenceInputs: useOverlap
              ? [spend.outRef]
              : [ref.outRef, ref.outRef],
            outputs: [
              makeBalancedOutput(spend, world.primaryKey.addressBytes, fee),
            ],
            fee,
            signers: [world.primaryKey.privateKey],
          }),
          mutationSummary: useOverlap
            ? "accepted L2 tx uses the same predecessor outRef as both spend_inputs[0] and reference_inputs[0]"
            : "accepted L2 tx repeats the same predecessor outRef twice in reference_inputs",
        };
      },
    ),
    forcedRejection(
      "inputSetUniqueness",
      "distinct-spend-and-ref",
      "inputSetUniqueness Dir B: valid forced tx with distinct spend & ref rejected as DuplicateInput",
      (_rng, world) => ({
        builtTx: makeValidPubkeySpendTx(world, {
          referenceInputs: [world.pubkeyEntries[1]!.outRef],
        }),
        reason: {
          DuplicateInput: {
            first_field_index: 0n,
            first_item_index: 0n,
            second_field_index: 1n,
            second_item_index: 0n,
          },
        },
        mutationSummary:
          "valid forced tx with distinct spend_inputs[0] and reference_inputs[0] rejected as DuplicateInput(0,0,1,0)",
      }),
    ),

    // 7. nonExistentInput (Dir A + Dir B)
    acceptedL2(
      "nonExistentInput",
      "absent-spend-input",
      "nonExistentInput Dir A: spend input absent from predecessor ledger",
      (rng, world) => ({
        ...makeSignedNativeTx({
          spendInputs: [makeSyntheticOutRef(rng, rng.int(4))],
          outputs: [makeLovelaceOutput(world, 5_000_000n)],
          fee: feeFor(world),
          signers: [world.primaryKey.privateKey],
        }),
        mutationSummary:
          "accepted L2 tx spends a random outRef absent from the predecessor ledger",
      }),
    ),
    forcedRejectionPubkey(
      "nonExistentInput",
      "present-spend-input",
      "nonExistentInput Dir B: valid forced tx rejected as InputNotFound(spend, 0)",
      { InputNotFound: { source_kind: 0n, input_index: 0n } },
      "valid forced tx spending a present predecessor UTxO rejected as InputNotFound(0, 0)",
    ),

    // 8. nonExistentInputNoIndex (Dir A — same-block producer output index out of range)
    acceptedL2(
      "nonExistentInputNoIndex",
      "same-block-out-of-range-spend",
      "nonExistentInputNoIndex Dir A: tx spends producer.txId#1 when same-block producer has only 1 output",
      (_rng, world) => {
        const producer = makeValidPubkeySpendTx(world);
        const badConsumer = makeSignedNativeTx({
          spendInputs: [
            encodeMidgardSpendInputItem({
              txId: producer.txId,
              outputIndex: 1,
            }),
          ],
          outputs: [makeLovelaceOutput(world, 3_000_000n)],
          fee: feeFor(world),
          signers: [world.primaryKey.privateKey],
        });
        return {
          events: [
            { kind: "l2", txId: producer.txId, txCbor: producer.txCbor },
            { kind: "l2", txId: badConsumer.txId, txCbor: badConsumer.txCbor },
          ],
          mutationSummary:
            "tx 1 spends tx 0's outputIndex=1 while same-block producer tx 0 only emitted 1 output",
        };
      },
    ),

    // 9. noReferenceInput (Dir A + Dir B)
    acceptedL2(
      "noReferenceInput",
      "absent-reference-input",
      "noReferenceInput Dir A: valid spend with nonexistent reference input",
      (rng, world) => ({
        ...makeValidPubkeySpendTx(world, {
          referenceInputs: [makeSyntheticOutRef(rng, rng.int(4))],
        }),
        mutationSummary:
          "accepted L2 tx has a valid spend plus a random reference input absent from the ledger",
      }),
    ),
    forcedRejection(
      "noReferenceInput",
      "present-reference-input",
      "noReferenceInput Dir B: valid forced tx with present ref input rejected as InputNotFound(ref, 0)",
      (_rng, world) => ({
        builtTx: makeValidPubkeySpendTx(world, {
          referenceInputs: [world.pubkeyEntries[1]!.outRef],
        }),
        reason: { InputNotFound: { source_kind: 1n, input_index: 0n } },
        mutationSummary:
          "valid forced tx referencing a present predecessor UTxO rejected as InputNotFound(1, 0)",
      }),
    ),

    // 10. referenceInputNoIdx (Dir A — same-block producer reference index out of range)
    acceptedL2(
      "referenceInputNoIdx",
      "same-block-out-of-range-ref",
      "referenceInputNoIdx Dir A: tx references producer.txId#1 when same-block producer has only 1 output",
      (_rng, world) => {
        const producer = makeValidPubkeySpendTx(world);
        const spendEntry = world.pubkeyEntries[1]!;
        const fee = feeFor(world);
        const badConsumer = makeSignedNativeTx({
          spendInputs: [spendEntry.outRef],
          referenceInputs: [
            encodeMidgardSpendInputItem({
              txId: producer.txId,
              outputIndex: 1,
            }),
          ],
          outputs: [
            makeBalancedOutput(spendEntry, world.primaryKey.addressBytes, fee),
          ],
          fee,
          signers: [world.primaryKey.privateKey],
        });
        return {
          events: [
            { kind: "l2", txId: producer.txId, txCbor: producer.txCbor },
            { kind: "l2", txId: badConsumer.txId, txCbor: badConsumer.txCbor },
          ],
          mutationSummary:
            "tx 1 validly spends pubkeyEntries[1] while referencing same-block producer tx 0's nonexistent outputIndex=1",
        };
      },
    ),

    // 11. resolvedOutputNonCanonical (Dir B spend + Dir B ref with canonical inline datum;
    //     note: LedgerStore.admit refuses non-canonical predecessor entries by invariant)
    forcedRejectionPubkey(
      "resolvedOutputNonCanonical",
      "canonical-spend-input",
      "resolvedOutputNonCanonical Dir B: valid forced tx spending canonical UTxO rejected as InputSpentOutputNonCanonical(0, 0)",
      { InputSpentOutputNonCanonical: { source_kind: 0n, input_index: 0n } },
      "valid forced tx spending canonical predecessor output rejected as InputSpentOutputNonCanonical(0, 0)",
    ),
    forcedRejection(
      "resolvedOutputNonCanonical",
      "canonical-inline-datum-ref",
      "resolvedOutputNonCanonical Dir B: valid forced tx referencing canonical inline-datum UTxO rejected as InputSpentOutputNonCanonical(1, 0)",
      (rng, baseWorld) => {
        const datumEntry: CanonicalLedgerEntry = {
          outRef: makeSyntheticOutRef(rng, 0),
          output: makeMultiAssetOutputCbor({
            addressBytes: baseWorld.primaryKey.addressBytes,
            lovelace: 6_000_000n,
            datumCbor: encodeCbor(rng.bigintBetween(0n, 100n)),
          }),
        };
        const world = withExtraPredecessorEntries(baseWorld, [datumEntry]);
        return {
          world,
          builtTx: makeValidPubkeySpendTx(world, {
            referenceInputs: [datumEntry.outRef],
          }),
          reason: {
            InputSpentOutputNonCanonical: { source_kind: 1n, input_index: 0n },
          },
          mutationSummary:
            "valid forced tx referencing canonical inline-datum UTxO rejected as InputSpentOutputNonCanonical(1, 0)",
        };
      },
    ),

    // 12. invalidRange (Dir A + Dir B)
    acceptedL2(
      "invalidRange",
      "excludes-block-slot-or-malformed",
      "invalidRange Dir A: accepted L2 tx validity range excludes blockSlot or has start > end",
      async (rng, world, ctx) => {
        const { startTime, endTime } = await computeBlockWindow(ctx, []);
        const blockSlot = ctx.blockSlotFor(endTime);
        const variant = rng.int(3);
        const range =
          variant === 0
            ? {
                validityIntervalStart: blockSlot + 5n,
                validityIntervalEnd: MIDGARD_POSIX_TIME_NONE,
                desc: `start=${(blockSlot + 5n).toString()} > blockSlot=${blockSlot.toString()}`,
              }
            : variant === 1 && blockSlot >= 5n
              ? {
                  validityIntervalStart: MIDGARD_POSIX_TIME_NONE,
                  validityIntervalEnd: blockSlot - 2n,
                  desc: `end=${(blockSlot - 2n).toString()} < blockSlot=${blockSlot.toString()}`,
                }
              : {
                  validityIntervalStart: blockSlot + 10n,
                  validityIntervalEnd: blockSlot + 5n,
                  desc: `malformed start=${(blockSlot + 10n).toString()} > end=${(blockSlot + 5n).toString()}`,
                };
        return {
          ...makeValidPubkeySpendTx(world, {
            validityIntervalStart: range.validityIntervalStart,
            validityIntervalEnd: range.validityIntervalEnd,
          }),
          startTimeOverride: startTime,
          endTimeOverride: endTime,
          mutationSummary: `accepted L2 tx has invalid validity range (${range.desc})`,
        };
      },
    ),
    forcedRejection(
      "invalidRange",
      "valid-forced-range",
      "invalidRange Dir B: valid L1-admissible forced tx rejected as ValidityIntervalExcludesBlockSlot / Malformed",
      (rng, world) => {
        const start = rng.int(2) === 0 ? 0n : MIDGARD_POSIX_TIME_NONE;
        const reason =
          rng.int(2) === 0
            ? ("ValidityIntervalMalformed" as const)
            : ("ValidityIntervalExcludesBlockSlot" as const);
        return {
          builtTx: makeValidPubkeySpendTx(world, {
            validityIntervalStart: start,
            validityIntervalEnd: MIDGARD_POSIX_TIME_NONE,
          }),
          reason,
          mutationSummary: `valid forced tx (start=${start.toString()}, end=NONE) rejected as ${reason}`,
        };
      },
    ),
  ];
};
