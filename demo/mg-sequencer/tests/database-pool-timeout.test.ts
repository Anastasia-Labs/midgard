import { SqlError } from "@effect/sql";
import { describe, expect, it } from "vitest";

import {
  DatabaseError,
  formatDatabaseError,
} from "../src/database/utils/common.js";

describe("formatDatabaseError", () => {
  it("preserves nested PostgreSQL connection error names and messages without statement parameters", () => {
    const postgresCause = Object.assign(
      new Error("write CONNECT_TIMEOUT postgres:5432"),
      { code: "CONNECT_TIMEOUT" },
    );
    const error = new DatabaseError({
      table: "mempool",
      message: "Failed to accept validated transactions",
      cause: new SqlError.SqlError({
        message: "Failed to execute statement",
        cause: postgresCause,
      }),
    });

    expect(formatDatabaseError(error)).toBe(
      "DatabaseError: Failed to accept validated transactions; cause=SqlError: Failed to execute statement; cause=Error: write CONNECT_TIMEOUT postgres:5432; codes=CONNECT_TIMEOUT",
    );
  });
});
