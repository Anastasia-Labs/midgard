import {
  decodeMidgardFieldPreimage,
  decodeMidgardNativeTxFullFromCanonicalCbor,
} from "@al-ft/midgard-core";
import { decodeMidgardForcedTxFullFromCanonicalCbor } from "@al-ft/midgard-core/codec/forced";
import type { EventKey, OperatorVerdict } from "@al-ft/midgard-sdk/core";

import {
  type DirectScriptMaterial,
  prepareDirectScriptMaterial,
} from "../direct-script-derivation/material.js";
import { shareDirectSourceIndex } from "../direct-script-derivation/source-index.js";
import type { CanonicalBlockEvidence } from "../evidence/canonical-block-evidence.js";
import type { Ledger } from "../ledger-store/index.js";
import { transactionVerified } from "../transaction-diagnosis.js";
import type { TransitionTraceReconstruction } from "../transition-trace/reconstruct.js";
import type { CanonicalViolationDetection } from "../workflow/classification.js";
import { eventSubject } from "../workflow/detection-subject.js";
import { replayCollector } from "../workflow/replay-prerequisite.js";
import {
  directPurposeEventKey,
  type DirectPurposeSourceCoordinate as Coordinate,
  unlessUnopened,
} from "./replay-support.js";

type Input = Readonly<{
  current: TransitionTraceReconstruction;
  predecessor?: Ledger;
}>;
type Fields = Readonly<{
  hasPurpose: () => boolean;
  hasWitness: () => boolean;
  hasRedeemer: () => boolean;
}>;
type Source = Fields &
  Readonly<{
    coordinate: Coordinate;
    eventKey: EventKey;
    verdict: OperatorVerdict | undefined;
    open: () => Promise<DirectScriptMaterial>;
  }>;

const sourceAt = (
  { current, predecessor }: Input,
  coordinate: Coordinate,
): Source | null => {
  const eventKey = directPurposeEventKey(current, coordinate);
  if (eventKey === null) return null;
  const forced =
    coordinate.sourceKind === 1
      ? current.forcedTransactions[coordinate.sourceIndex]
      : undefined;
  const entry = forced ?? current.transactions[coordinate.sourceIndex]!;
  const decode =
    forced === undefined
      ? decodeMidgardNativeTxFullFromCanonicalCbor
      : decodeMidgardForcedTxFullFromCanonicalCbor;
  let decoded: ReturnType<typeof decode> | undefined;
  const full = () => (decoded ??= decode(entry.fullTransactionCbor));
  const present = (field: Uint8Array) =>
    decodeMidgardFieldPreimage(field).length > 0;
  let purpose: boolean | undefined;
  let redeemer: boolean | undefined;
  let material: Promise<DirectScriptMaterial> | undefined;
  return {
    coordinate,
    eventKey,
    hasPurpose: () => {
      const { body } = full();
      return (purpose ??= [
        body.spendInputsPreimageCbor,
        body.outputsPreimageCbor,
        body.requiredObserversPreimageCbor,
        body.mintPreimageCbor,
      ].some(present));
    },
    hasWitness: () => present(full().witnessSet.scriptTxWitsPreimageCbor),
    hasRedeemer: () =>
      (redeemer ??= present(full().witnessSet.redeemerTxWitsPreimageCbor)),
    verdict: forced?.value.verdict,
    open: () =>
      (material ??= prepareDirectScriptMaterial({
        current,
        eventKey,
        predecessor,
      })),
  };
};

export type DirectPurposeScan<
  T extends CanonicalViolationDetection = CanonicalViolationDetection,
> = {
  visit: (source: Source) => Promise<void>;
  findings: () => readonly T[];
};

/** Each transaction has one authenticated opening for the duration of the
 * visit. Each family owns its findings, prerequisites and errors, in source
 * order. No opening or failure survives into a different block replay. */
export async function visitDirectSources(
  input: Input,
  scans: readonly DirectPurposeScan[],
) {
  const { current } = input;
  for (const sourceKind of [0, 1] as const) {
    const entries =
      sourceKind === 0 ? current.transactions : current.forcedTransactions;
    for (let sourceIndex = 0; sourceIndex < entries.length; sourceIndex++) {
      if (
        sourceKind === 0 &&
        transactionVerified(current, current.transactions[sourceIndex]!.txId)
      )
        continue;
      const source = sourceAt(input, { sourceKind, sourceIndex });
      if (source === null) continue;
      let release: (() => void) | undefined;
      const visit = {
        ...source,
        open: async () => {
          const material = await source.open();
          release ??= shareDirectSourceIndex(material);
          return material;
        },
      };
      try {
        for (const scan of scans) await scan.visit(visit);
      } finally {
        release?.();
      }
    }
  }
}

export const directPurposeRule = <
  T extends { readonly detectionId: string },
>(rule: {
  readonly violationId: string;
  readonly candidate: (
    fields: Fields,
    verdict: OperatorVerdict | undefined,
  ) => boolean;
  readonly allowUnopened: (verdict: OperatorVerdict | undefined) => boolean;
  readonly inspect: (
    material: DirectScriptMaterial,
    coordinate: Coordinate,
  ) => Promise<T | null>;
  readonly diagnostic: (prepared: T) => string;
}) => {
  const evaluate = async ({ coordinate, eventKey, open }: Source) => {
    const material = await open();
    const finding = await rule.inspect(material, coordinate);
    return finding === null
      ? null
      : { ...finding, material, coordinate, eventKey };
  };
  const plan = (source: Source) =>
    rule.allowUnopened(source.verdict)
      ? unlessUnopened(() => evaluate(source))
      : evaluate(source);
  const prepare = async (
    input: Input & { readonly coordinate: Coordinate },
  ) => {
    const source = sourceAt(input, input.coordinate);
    return source === null ? null : plan(source);
  };
  const detectAt = async (headerHash: string, source: Source) => {
    const prepared = await plan(source);
    return prepared === null
      ? null
      : {
          ...eventSubject(prepared.eventKey),
          detectionId: prepared.detectionId,
          headerHash,
          violationId: rule.violationId,
          position: BigInt(source.coordinate.sourceIndex),
          diagnostic: rule.diagnostic(prepared),
          prepared,
        };
  };
  type Finding = NonNullable<Awaited<ReturnType<typeof detectAt>>>;
  const scan = (headerHash: string): DirectPurposeScan<Finding> => {
    const collector = replayCollector<Finding>();
    return {
      visit: async (source) => {
        try {
          if (!rule.candidate(source, source.verdict)) return;
          const finding = await detectAt(headerHash, source);
          if (finding !== null) collector.add(finding);
        } catch (error) {
          collector.fail(error);
        }
      },
      findings: collector.findings,
    };
  };
  const detect = async ({
    block,
    predecessor,
  }: {
    readonly block: CanonicalBlockEvidence;
    readonly predecessor?: Ledger;
  }) => {
    const pass = scan(block.headerHash);
    await visitDirectSources({ current: block.reconstruction, predecessor }, [
      pass,
    ]);
    return pass.findings();
  };
  return { prepare, detect, scan };
};
export const isRejection = (verdict: OperatorVerdict | undefined) =>
  verdict !== undefined && verdict !== "ForcedTxValid";
