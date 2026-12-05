import { disposableDatabaseName } from "@al-ft/midgard-test-support/database-identity";
import { describe, expect, it } from "vitest";

describe("disposableDatabaseName", () => {
  it.each([
    "midgard",
    "production",
    'midgard_test"; DROP DATABASE midgard;--',
    "midgard_test_".repeat(10),
  ])("refuses destructive or injectable database identity %s", (prefix) => {
    expect(() => disposableDatabaseName(prefix, 1)).toThrow(
      "Disposable database prefix",
    );
  });
});
