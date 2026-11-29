/**
 * The node's database initialization at startup (stage
 * `database_initialization`), run under the instance lock and before
 * protocol initialization and the L1 follower: the schema gate
 * (`InitDB.program`), then the deployment record (`node_deployment`), which
 * binds the database to the configured deployment. It also drops the commit
 * material the previous process stored with its transaction deltas
 * (`MempoolTxDeltasDB.clearMaterial`): material holds what that process
 * derived under its own code and configuration, so no commit of this process
 * may read it.
 *
 * A database bound to another deployment fails it with
 * `NodeDeploymentMismatch`, which nothing retries: startup fails before any
 * step publishes, follows or writes anything under the configured
 * deployment. A start without a deployment manifest records nothing
 * (`node-deployment.ts`).
 */
import { Effect } from "effect";

import { InitDB, MempoolTxDeltasDB } from "../database/index.js";
import * as NodeDeployment from "../database/node-deployment.js";
import { ContractDeploymentIdentity } from "../services/midgard-contracts.make-midgard-contract-runtime.js";

export const initializeNodeDatabase = Effect.gen(function* () {
  yield* InitDB.program;
  yield* MempoolTxDeltasDB.clearMaterial;
  const { hubOraclePolicyId } = yield* ContractDeploymentIdentity;
  if (hubOraclePolicyId !== undefined)
    yield* NodeDeployment.record(hubOraclePolicyId);
});
