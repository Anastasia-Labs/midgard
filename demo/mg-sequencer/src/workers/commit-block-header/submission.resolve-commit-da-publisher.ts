import { maxDaPayloadInnerBytes } from "@al-ft/midgard-core/da-payload-sizing";
import type { DaPublisher } from "@al-ft/midgard-da";
import type * as SDKCore from "@al-ft/midgard-sdk/core";
import { Effect } from "effect";

import { resolveSequencerDaPublisher } from "../../da/da-backend.js";
import { PendingBlockFinalizationsDB } from "../../database/index.js";
import { DatabaseError } from "../../database/utils/common.js";
import { NodeConfig } from "../../services/config.make-config.js";
import { Lucid } from "../../services/lucid.js";
import type { ContractDeploymentIdentityValue } from "../../services/midgard-contracts.load-reference-script-auth-validator.js";

/**
 * The deployment's DA publisher, and the largest inner DaPayloadV1 a block may
 * carry: the V1 submit frame's bound, capped by what that backend accepts.
 * Block planning and the pre-submit check both size against it, so a block
 * the backend would refuse is never built.
 */
export const resolveCommitDaPublisher = (input: {
  readonly contracts: Pick<
    SDKCore.MidgardValidators,
    "daScheme" | "daParamsGovernor" | "daBondPool" | "daVerifier"
  >;
  readonly deploymentIdentity?: ContractDeploymentIdentityValue;
  readonly hubOraclePolicyId?: string;
}): Effect.Effect<
  { readonly daPublisher: DaPublisher; readonly innerLimit: number },
  DatabaseError,
  Lucid | NodeConfig
> =>
  Effect.gen(function* () {
    const lucid = yield* Lucid;
    const mode = (yield* NodeConfig).MIDGARD_DA_PAYLOAD_ENVELOPE;
    const daPublisher = yield* Effect.tryPromise({
      try: () =>
        resolveSequencerDaPublisher({
          contracts: input.contracts,
          ...(input.deploymentIdentity === undefined
            ? {}
            : { deploymentIdentity: input.deploymentIdentity }),
          ...(input.hubOraclePolicyId === undefined
            ? {}
            : { hubOraclePolicyId: input.hubOraclePolicyId }),
          lucid: lucid.api,
        }),
      catch: (cause) =>
        new DatabaseError({
          table: PendingBlockFinalizationsDB.tableName,
          message: "Failed to resolve DA publisher before commit",
          cause,
        }),
    });
    const innerLimit = Math.min(
      maxDaPayloadInnerBytes(mode),
      daPublisher.maxPayloadInnerBytes(mode),
    );
    return { daPublisher, innerLimit };
  });
