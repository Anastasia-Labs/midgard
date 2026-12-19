/**
 * Proof acquisition and local cryptographic verification for permissionless
 * `midgard-user claim-payout`. Every proof (`--node-endpoint`, `--proof-file`,
 * or `--da-payload-file`) is locally verified against on-chain
 * `ConfirmedState.mmr_root` (bagged MMR) and the opened leaf's
 * `withdrawals_root` using the L1 order's authenticated `event.id` and
 * map-order-preserving `event.info` before any transaction is built, signed, or
 * submitted.
 */
import { ensureHash32 } from "@al-ft/midgard-core/codec/hash";
import {
  buildMidgardMpfProofFoldTrace,
  type MidgardMpfProofStep,
} from "@al-ft/midgard-core/mpf-proof-fold";
import {
  aikenSerialisedPlutusDataCborPreservingMapOrder,
  plutusConstrFieldCbor,
  replacePlutusConstrFieldCbor,
} from "@al-ft/midgard-core/plutus-data-cbor";
import * as SDKCore from "@al-ft/midgard-sdk/core";
import * as SDKStateQueue from "@al-ft/midgard-sdk/state-queue";
import { buildPhasMembershipProof } from "@al-ft/midgard-validation/phas-proof";
import { Data, type LucidEvolution, type UTxO } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import {
  decodeProofCbor,
  type InvalidWithdrawalValidity,
  type LoadedDaPayload,
  type ParsedProofFile,
  parseValidity,
  type ResolvedEventProof,
} from "./claim-payout-files.js";
import { type UserNode } from "./node.js";
import { refuse } from "./options.js";

export type ClaimProofSources = Readonly<{
  node?: UserNode;
  daPayload?: LoadedDaPayload;
  proofFile?: ParsedProofFile;
}>;

const sdkProofToFoldSteps = (proof: SDKCore.Proof): MidgardMpfProofStep[] =>
  proof.map((step) => {
    if ("Branch" in step) {
      return {
        kind: "branch",
        skip: Number(step.Branch.skip),
        neighbors: Buffer.from(step.Branch.neighbors, "hex"),
      };
    }
    if ("Fork" in step) {
      return {
        kind: "fork",
        skip: Number(step.Fork.skip),
        neighbor: {
          nibble: Number(step.Fork.neighbor.nibble),
          prefix: Buffer.from(step.Fork.neighbor.prefix, "hex"),
          root: ensureHash32(
            Buffer.from(step.Fork.neighbor.root, "hex"),
            "claim_payout.fork.root",
          ),
        },
      };
    }
    return {
      kind: "leaf",
      skip: Number(step.Leaf.skip),
      key: ensureHash32(
        Buffer.from(step.Leaf.key, "hex"),
        "claim_payout.leaf.key",
      ),
      value: ensureHash32(
        Buffer.from(step.Leaf.value, "hex"),
        "claim_payout.leaf.value",
      ),
    };
  });

export const withdrawalInfoCborWithValidity = (
  infoCborHex: string,
  validityOverride?: InvalidWithdrawalValidity,
): string =>
  validityOverride === undefined
    ? infoCborHex
    : aikenSerialisedPlutusDataCborPreservingMapOrder(
        replacePlutusConstrFieldCbor(
          infoCborHex,
          [2],
          Data.to(validityOverride, SDKCore.WithdrawalValidity),
        ),
      );

export const fetchConfirmedStateUtxo = async (
  lucid: LucidEvolution,
  stateQueue: SDKCore.AuthenticatedValidator,
): Promise<
  Readonly<{ utxo: UTxO; state: SDKCore.ConfirmedState }> | undefined
> => {
  const fetched = await Effect.runPromise(
    Effect.either(
      SDKStateQueue.fetchConfirmedStateUTxOProgram(lucid, {
        stateQueueAddress: stateQueue.spendingScriptAddress,
        stateQueuePolicyId: stateQueue.policyId,
      }),
    ),
  );
  if (fetched._tag === "Left") {
    const err = fetched.left;
    if (
      err instanceof SDKStateQueue.StateQueueError &&
      String(err.cause ?? "").includes("(got 0)")
    ) {
      return undefined;
    }
    return refuse(
      `Failed to read on-chain ConfirmedState UTxO: ${err.message} (${String(err.cause ?? "")}).`,
    );
  }
  return { utxo: fetched.right.utxo.utxo, state: fetched.right.state };
};

export const verifyBlockProofAgainstConfirmedState = (input: {
  readonly confirmedState: SDKCore.ConfirmedState;
  readonly blockProof: SDKCore.EventBlockProof;
  readonly sourceLabel: string;
}): void => {
  if (
    !SDKCore.mmrVerifyEventBlockProof(
      input.confirmedState.mmrRoot,
      input.blockProof,
    )
  ) {
    return refuse(
      `MMR block proof from ${input.sourceLabel} failed local verification against on-chain ConfirmedState.mmr_root (${input.confirmedState.mmrRoot}).`,
    );
  }
};

export const verifyAndBuildMembershipProof = async (input: {
  readonly domain: SDKCore.RootDomain;
  readonly expectedRootHex: string;
  readonly keyCborHex: string;
  readonly valueCborHex: string;
  readonly phasRoot: string;
  readonly count: bigint;
  readonly proof: SDKCore.Proof;
  readonly sourceLabel: string;
}): Promise<SDKCore.RawRootMembershipProof> => {
  let computedPhasRoot: string;
  try {
    const trace = buildMidgardMpfProofFoldTrace({
      key: Buffer.from(input.keyCborHex, "hex"),
      value: Buffer.from(input.valueCborHex, "hex"),
      steps: sdkProofToFoldSteps(input.proof),
    });
    computedPhasRoot = Buffer.from(trace.terminal.includingRoot).toString(
      "hex",
    );
  } catch (cause) {
    return refuse(
      `Invalid MPF membership proof from ${input.sourceLabel}: ${cause instanceof Error ? cause.message : String(cause)}`,
    );
  }
  if (computedPhasRoot !== input.phasRoot.toLowerCase()) {
    return refuse(
      `MPF membership proof from ${input.sourceLabel} failed local verification (computed phas_root ${computedPhasRoot} !== claimed ${input.phasRoot}).`,
    );
  }
  const computedCountedRoot = await Effect.runPromise(
    SDKCore.commitCountedRootProgram({
      domain: input.domain,
      phasRoot: computedPhasRoot,
      count: input.count,
    }),
  );
  if (computedCountedRoot !== input.expectedRootHex.toLowerCase()) {
    return refuse(
      `MPF membership proof from ${input.sourceLabel} does not open ConfirmedState MMR leaf root (computed ${computedCountedRoot} !== leaf ${input.expectedRootHex}).`,
    );
  }
  return {
    domain: input.domain,
    root: input.expectedRootHex.toLowerCase(),
    phas_root: computedPhasRoot,
    count: input.count,
    key: input.keyCborHex,
    value: input.valueCborHex,
    proof: input.proof,
  };
};

const buildDaEntryProof = async (
  headerHash: string,
  entries: readonly (readonly [string, string])[],
  eventIdHex: string,
  infoHex: string,
  validity?: SDKCore.WithdrawalValidity,
): Promise<ResolvedEventProof> => {
  const built = await buildPhasMembershipProof(
    entries.map(([k, v]) => ({
      key: Buffer.from(k, "hex"),
      value: Buffer.from(v, "hex"),
    })),
    Buffer.from(eventIdHex, "hex"),
    Buffer.from(infoHex, "hex"),
  );
  return {
    headerHash,
    phasRoot: built.phasRoot,
    count: built.count,
    proof: Data.from(built.proofCborHex, SDKCore.Proof),
    ...(validity === undefined ? {} : { validity }),
  };
};

export const resolveWithdrawalProof = async (
  eventIdHex: string,
  sources: ClaimProofSources,
  confirmedState: SDKCore.ConfirmedState,
): Promise<
  | Readonly<{
      proof: ResolvedEventProof;
      blockProof: SDKCore.EventBlockProof;
      label: string;
    }>
  | undefined
> => {
  if (sources.proofFile !== undefined) {
    return {
      proof: sources.proofFile.withdrawal,
      blockProof: sources.proofFile.mmrProof,
      label: "--proof-file",
    };
  }
  if (sources.daPayload !== undefined) {
    const infoHex = sources.daPayload.withdrawalByEventId.get(eventIdHex);
    if (infoHex === undefined) {
      return refuse(
        `Withdrawal event ${eventIdHex} was not found in --da-payload-file (block ${sources.daPayload.headerHash}).`,
      );
    }
    if (confirmedState.eventBlocksCount === 0n) {
      return undefined;
    }
    if (confirmedState.eventBlocksCount > 1n) {
      return refuse(
        `ConfirmedState already holds ${confirmedState.eventBlocksCount.toString()} MMR event blocks; a single --da-payload-file cannot construct a multi-block MMR proof. Use --proof-file (including mmrProof) or --node-endpoint.`,
      );
    }
    const validity = Data.from(
      plutusConstrFieldCbor(infoHex, [2]),
      SDKCore.WithdrawalValidity,
    );
    return {
      proof: await buildDaEntryProof(
        sources.daPayload.headerHash,
        sources.daPayload.withdrawals,
        eventIdHex,
        infoHex,
        validity,
      ),
      blockProof: SDKCore.buildEventBlockProof(
        [
          {
            withdrawalsRoot: sources.daPayload.withdrawalsRoot,
            forcedTransactionsRoot: sources.daPayload.forcedTransactionsRoot,
          },
        ],
        0,
      ),
      label: "--da-payload-file",
    };
  }
  if (sources.node !== undefined) {
    if (sources.node.withdrawalStatus === undefined) {
      return refuse(
        "The configured --node-endpoint does not support GET /withdrawal-status.",
      );
    }
    const status = await sources.node.withdrawalStatus(eventIdHex);
    if (
      status === undefined ||
      status.headerHash === null ||
      status.membership === null ||
      status.mmrProof === null
    ) {
      return undefined;
    }
    const validity = parseValidity(
      status.validity,
      status.validityCbor,
      "mg-node validity",
    );
    return {
      proof: {
        headerHash: status.headerHash,
        phasRoot: status.membership.phasRoot,
        count: status.membership.count,
        proof: decodeProofCbor(
          status.membership.proofCbor,
          "mg-node proofCbor",
        ),
        ...(validity === undefined ? {} : { validity }),
      },
      blockProof: status.mmrProof,
      label: "--node-endpoint",
    };
  }
  return undefined;
};
