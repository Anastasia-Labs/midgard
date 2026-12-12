/**
 * Keeping a statement under the bind-parameter limit. postgres.js refuses a
 * statement with 65,534 or more parameters, and one block holds more ids and
 * rows than that: up to 150,000 transactions and 600,000 ledger operations.
 */
import type { SqlClient } from "@effect/sql";
import type { PgClient } from "@effect/sql-pg/PgClient";

const MAX_STATEMENT_PARAMETERS = 65_533;

/**
 * `values` as one `bytea[]` parameter, for
 * `column = ANY(${byteaArray(sql, ids)}::bytea[])`. `sql.in(ids)` binds one
 * parameter for each id. Each element goes in PostgreSQL's bytea text form,
 * which is how @effect/sql-pg binds an array, and the statement casts it.
 */
export const byteaArray = (
  sql: SqlClient.SqlClient,
  values: readonly (Uint8Array | null)[],
) =>
  (sql as PgClient).array(
    values.map((value) => {
      if (value === null) return null;
      const bytes = Buffer.isBuffer(value)
        ? value
        : Buffer.from(value.buffer, value.byteOffset, value.byteLength);
      return `\\x${bytes.toString("hex")}`;
    }),
  );

/**
 * `rows` split so that an `INSERT` of each part, binding one parameter for
 * each column of each row, stays under the limit. Every row has the columns
 * of the first.
 */
export const insertableParts = <Row extends object>(
  rows: readonly Row[],
): readonly (readonly Row[])[] => {
  if (rows.length === 0) return [];
  const rowsPerStatement = Math.floor(
    MAX_STATEMENT_PARAMETERS / Object.keys(rows[0]!).length,
  );
  if (rows.length <= rowsPerStatement) return [rows];
  const parts: (readonly Row[])[] = [];
  for (let at = 0; at < rows.length; at += rowsPerStatement)
    parts.push(rows.slice(at, at + rowsPerStatement));
  return parts;
};
