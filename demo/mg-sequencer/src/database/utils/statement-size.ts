/**
 * Keeping a statement under the bind-parameter limit. postgres.js refuses a
 * statement with 65,534 or more parameters, and one block holds more ids and
 * rows than that: up to 150,000 transactions and 600,000 ledger operations.
 */
const MAX_STATEMENT_PARAMETERS = 65_533;

/**
 * One bound parameter for `ANY(${byteaArray(ids)}::bytea[])`. Bind the
 * array literal directly so the driver needn't escape every hex string
 * and PostgreSQL needn't convert a text[] element by element. Escape
 * the bytea prefix once for the array parser. NULL and empty bytes differ.
 */
export const byteaArray = (values: readonly (Uint8Array | null)[]): string => {
  const elements = values.map((value) => {
    if (value === null) return "NULL";
    const bytes = Buffer.isBuffer(value)
      ? value
      : Buffer.from(value.buffer, value.byteOffset, value.byteLength);
    return `\\\\x${bytes.toString("hex")}`;
  });
  return `{${elements.join(",")}}`;
};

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
