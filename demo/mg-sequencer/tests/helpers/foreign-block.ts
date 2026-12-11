/**
 * A block another operator made, as the import tests hand it to readers: the
 * block as a test states it, its header and header hash, its DA bytes and the
 * view a reader decodes from those bytes.
 */
import { NAMED_NETWORK_L1_SLOT_CONFIGS } from "@al-ft/midgard-core/l1-slot-config";
import { forcedVerdictForRejection } from "@al-ft/midgard-fault-proofs/workflow/forced-rejection-reason";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKDa from "@al-ft/midgard-sdk/da";
import {
  type DaBlock,
  daBlockEnvelope,
} from "@al-ft/midgard-sdk/test-support/da-block-bytes";
import { Effect } from "effect";

import { verifyAndImportBlock } from "../../src/mpf/verified-block-import.js";
import { computeDaPayloadRoots } from "../../src/workers/commit-block-header/da-payload.compute-da-payload-roots.js";
import { ledgerOf } from "./ledger-of.js";

export type ForeignBlock = Readonly<{
  block: DaBlock;
  header: SDK.Header;
  headerHash: string;
  /** The identity envelope a DA source serves for the block. */
  bytes: Buffer;
  /** What `decodeDaBlockView` reads from `bytes`. */
  view: SDKDa.DaBlockView;
}>;

/** `block` under its header as given: only the header hash is derived. */
export const rehash = async (block: DaBlock): Promise<ForeignBlock> => {
  const bytes = await daBlockEnvelope(block);
  return {
    block,
    header: block.header,
    headerHash: await Effect.runPromise(SDK.hashBlockHeader(block.header)),
    bytes,
    view: await SDKDa.decodeDaBlockView(bytes),
  };
};

/**
 * `block` under a header whose roots are the ones its entries build, as a
 * reader builds them from the view. The header pins the validation-trace
 * pair to the empty tree; the block keeps its trace members.
 */
export const rebind = async (block: DaBlock): Promise<ForeignBlock> => {
  const { view } = await rehash(block);
  const roots = await Effect.runPromise(
    computeDaPayloadRoots(view, block.header.utxosRoot),
  );
  return rehash({
    ...block,
    header: {
      ...block.header,
      ...roots,
      validationTracesRoot: SDK.EMPTY_MERKLE_TREE_ROOT,
      validationTraceCount: 0n,
    },
  });
};

/** `foreign` under a header that commits its built validation-trace pair. */
export const withBuiltValidationTracePair = async (foreign: ForeignBlock) => {
  const traces = (foreign.block.validationTraces ?? []).map(
    ([key, value]): SDKDa.DaPayloadEntry => [key, value],
  );
  const { validationTracesRoot } = await Effect.runPromise(
    computeDaPayloadRoots(foreign.view, foreign.header.utxosRoot, traces),
  );
  return rehash({
    ...foreign.block,
    header: {
      ...foreign.header,
      validationTracesRoot,
      validationTraceCount: BigInt(traces.length),
    },
  });
};

const imported = (
  foreign: ForeignBlock,
  overrides: Partial<Parameters<typeof verifyAndImportBlock>[0]> = {},
) =>
  Effect.promise(() => ledgerOf([])).pipe(
    Effect.flatMap((parent) =>
      verifyAndImportBlock({
        header: foreign.header,
        headerHash: foreign.headerHash,
        parentHeaderHash: foreign.header.prevHeaderHash,
        parent,
        view: foreign.view,
        expectedNetworkId: 0n,
        minFeeA: 0n,
        minFeeB: 0n,
        blockSlot: 0n,
        // The fixture block's node time; its traces were built at this clock.
        blockTimeMs: 2,
        l1SlotConfig: NAMED_NETWORK_L1_SLOT_CONFIGS.Preprod,
        replayUserEvent: () => Effect.die("fixture has no user event"),
        verifyForcedSource: ({ source, canonicalTransactionCbor, rejection }) =>
          Effect.gen(function* () {
            const { encodeForcedInclusionValueV1 } = yield* Effect.promise(
              () => import("../../src/database/forcedTransactions.js"),
            );
            const encoded = yield* encodeForcedInclusionValueV1({
              nativeTxCbor: canonicalTransactionCbor,
              verdict:
                rejection === undefined
                  ? "ForcedTxValid"
                  : forcedVerdictForRejection(rejection),
            });
            if (encoded.value.toString("hex") !== source[1])
              return yield* Effect.fail(new Error("forced verdict mismatch"));
          }),
        ...overrides,
      }),
    ),
  );

/** The import of `foreign` on an empty parent, unless `overrides` say otherwise. */
export const verdict = (
  foreign: ForeignBlock,
  overrides: Partial<Parameters<typeof verifyAndImportBlock>[0]> = {},
) => Effect.runPromise(Effect.either(imported(foreign, overrides)));
