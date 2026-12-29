import { EXPECTED_NETWORK_ID } from "@al-ft/midgard-core/deployment-profile";
import { blockSlotFromTime } from "@al-ft/midgard-core/l1-slot-config";
/**
 * One block's replay for the replayed ledger (`replayed-ledger.ts`): its
 * authenticated header, and the replay of its DA contents over its parent's
 * ledger, with every failure sorted into the block's refusal, a wait for a
 * bound copy, or a local fault.
 */
import * as SDK from "@al-ft/midgard-sdk/core";
import { Cause, Effect, Exit } from "effect";

import { isReplayLocalFault, ReplayLocalFault } from "./block-replay.faults.js";
import { replayBlockEvents } from "./block-replay.js";
import type { Ledger } from "./ledger-store/index.js";
import type {
  ReplayedBlock,
  ReplayedLedgerRefusal,
  ReplayedLedgerSource,
} from "./replayed-ledger.js";

/** Whether `error` is a script run left without a verdict
 * (`ScriptEvaluationIndeterminateError`), matched by its tag. */
const isScriptEvaluationIndeterminate = (error: unknown): error is Error =>
  error instanceof Error &&
  (error as { readonly _tag?: unknown })._tag ===
    "ScriptEvaluationIndeterminate";

const hashOf = (header: SDK.Header) =>
  Effect.runPromise(SDK.hashBlockHeader(header));

/** The header of `headerHash`, or `undefined` when the source has none. */
export const authenticHeader = async (
  source: Pick<ReplayedLedgerSource, "headerAt">,
  headerHash: string,
): Promise<SDK.Header | undefined> => {
  const header = await source.headerAt(headerHash);
  if (header === undefined) return undefined;
  if ((await hashOf(header)) !== headerHash)
    throw new Error(`the header served for ${headerHash} is another block's`);
  return header;
};

/**
 * The ledger after replaying `block` over `parent`, or `undefined` when the
 * replay is refused (reported through `refuse`). A local fault is raised,
 * never refused: it says nothing about the block, so the block is replayed
 * again.
 */
export const replayBlock = async (input: {
  readonly block: ReplayedBlock;
  readonly parent: Ledger;
  readonly source: ReplayedLedgerSource;
  readonly refuse: (refusal: ReplayedLedgerRefusal) => void;
}): Promise<Ledger | undefined> => {
  const { block, source } = input;
  const { headerHash, header } = block;
  const { protocolFees, ...replayMaterial } = await source.materialFor(block);
  const params = protocolFees ?? (await source.protocolFees());
  const exit = await Effect.runPromiseExit(
    replayBlockEvents({
      header,
      parent: input.parent,
      expectedNetworkId: EXPECTED_NETWORK_ID,
      ...params,
      blockSlot: blockSlotFromTime(
        params.l1SlotConfig,
        BigInt(replayMaterial.blockTimeMs),
      ),
      view: block.view,
      ...replayMaterial,
    }),
  );
  if (Exit.isSuccess(exit)) return exit.value;
  // A script run left without a verdict is a local fault too: verdict mode
  // leaves that only when the evaluator itself failed.
  const causes = [...Cause.defects(exit.cause), ...Cause.failures(exit.cause)];
  const local = causes.find(isReplayLocalFault);
  if (local !== undefined) throw local;
  const noVerdict = causes.find(isScriptEvaluationIndeterminate);
  if (noVerdict !== undefined)
    throw new ReplayLocalFault({
      message: `the replay of ${headerHash} has no script verdict: ${noVerdict.message}`,
      cause: noVerdict,
    });
  const detail = String(exit.cause);
  input.refuse({ headerHash, kind: "replay-refused", detail });
  return undefined;
};
