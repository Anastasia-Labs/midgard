import postgres from "postgres";

import type { AcceptanceNativePayoutScope } from "./acceptance-native-boundary.js";
import {
  AcceptanceReadSockets,
  acceptanceRemainingMs,
} from "./acceptance-payout-sources.js";
import { requireAcceptance } from "./acceptance-payout-types.js";
import type { RunEnv } from "./layout.js";

export type AcceptanceSettlementSnapshot = {
  generation: string;
  hubOraclePolicyId: string;
};

/**
 * Dedicated read-only connection. Verifies the node's follower write gate is
 * currently published and that its deployment identity belongs exclusively to
 * `hubOraclePolicyId`. No normal service/schema/owner layer is instantiated.
 */
export const readAcceptanceSettlements = async (
  run: RunEnv,
  scope: AcceptanceNativePayoutScope,
  hubOraclePolicyId: string,
): Promise<AcceptanceSettlementSnapshot> => {
  requireAcceptance(
    /^[0-9a-f]{56}$/u.test(hubOraclePolicyId),
    "invalid deployment for settlement read",
  );
  acceptanceRemainingMs(scope);
  const sockets = new AcceptanceReadSockets(scope);
  const options = {
    host: "127.0.0.1",
    port: run.postgresPort,
    username: run.postgresUser,
    password: run.postgresPassword,
    database: run.postgresDatabase,
    max: 1,
    fetch_types: false,
    prepare: false,
    connect_timeout: 5,
    connection: {
      default_transaction_read_only: true,
      statement_timeout: 5000,
      application_name: "midgard-exact-payout-reader",
    },
    onnotice: () => {},
    // Postgres.js's documented custom socket option is absent from its type declaration.
    socket: () =>
      new Promise<ReturnType<AcceptanceReadSockets["open"]>>(
        (resolve, reject) => {
          let socket: ReturnType<AcceptanceReadSockets["open"]>;
          try {
            socket = sockets.open();
          } catch {
            reject(new Error("settlement read scope revoked before connect"));
            return;
          }
          const failed = () =>
            reject(new Error("settlement read connection closed"));
          socket.once("error", failed);
          socket.once("close", failed);
          socket.connect(run.postgresPort, "127.0.0.1", () => {
            socket.off("error", failed);
            socket.off("close", failed);
            resolve(socket);
          });
        },
      ),
  };
  const sql = postgres(options);
  try {
    const result = await sql.begin("read only", async (read) => {
      scope.assertCurrent();
      const gate = await read<
        { generation: string }[]
      >`SELECT applied_generation::text AS generation
        FROM node_follower_write_gate WHERE singleton
        AND pending_reason IS NULL AND applied_generation IS NOT NULL`;
      scope.assertCurrent();
      requireAcceptance(
        gate.length === 1 && /^[0-9]+$/u.test(gate[0]!.generation),
        "settlement follower view is not currently published",
      );
      const deployments = await read<
        { hub_oracle_policy_id: string }[]
      >`SELECT hub_oracle_policy_id FROM node_deployment`;
      scope.assertCurrent();
      requireAcceptance(
        deployments.length === 1 &&
          deployments[0]!.hub_oracle_policy_id === hubOraclePolicyId,
        "node store holds another or missing deployment identity",
      );
      return {
        generation: gate[0]!.generation,
        hubOraclePolicyId: deployments[0]!.hub_oracle_policy_id,
      };
    });
    scope.assertCurrent();
    return result;
  } catch {
    throw new Error("exact payout: read-only settlement source refused");
  } finally {
    await Promise.all([sql.end({ timeout: 0 }), sockets.close()]);
  }
};
