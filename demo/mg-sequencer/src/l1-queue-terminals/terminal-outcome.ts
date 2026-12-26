/**
 * A header's newest queue terminal, as a SQL fragment with no service
 * behind it, so a pure derivation (the own-block status,
 * `pendingBlockFinalizations.status-sql.ts`) can read it.
 */
import type { SqlClient } from "@effect/sql";

import { QUEUE_TERMINALS_TABLE } from "./schema.js";

/** The newest terminal outcome of `headerColumn`'s header, or NULL. */
export const newestTerminalOutcome = (
  sql: SqlClient.SqlClient,
  headerColumn: string,
) => sql`(
  SELECT CASE terminal.terminal_outcome
    WHEN 'merged_prefix' THEN 'merged'
    ELSE terminal.terminal_outcome END
  FROM ${sql(QUEUE_TERMINALS_TABLE)} AS terminal
  WHERE terminal.header_hash = ${sql(headerColumn)}
  ORDER BY terminal.height DESC, terminal.tx_index DESC
  LIMIT 1)`;
