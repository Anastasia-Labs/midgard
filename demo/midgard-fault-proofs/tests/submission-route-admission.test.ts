import { FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER } from "@al-ft/midgard-sdk/core";
import { describe, expect, it } from "vitest";

import { main } from "../src/bin.js";
import { usage } from "../src/bin.parsed-args.js";
import {
  ADMITTED_SUBMIT_INIT_CATEGORIES,
  rejectUnadmittedSubmitInitCategory,
  UNADMITTED_SUBMISSION_ROUTE_ERROR_PREFIX,
} from "../src/submission-route-admission.js";
import { submitInitFromFiles } from "../src/submit-init.submit-init.js";

describe("submission route admission", () => {
  it("admits only catalogue categories, each once", () => {
    const catalogue = new Set<string>(FRAUD_PROOF_CATALOGUE_CATEGORY_ORDER);
    for (const fraudCategory of ADMITTED_SUBMIT_INIT_CATEGORIES) {
      expect(catalogue.has(fraudCategory)).toBe(true);
    }
    expect(ADMITTED_SUBMIT_INIT_CATEGORIES).toHaveLength(
      new Set(ADMITTED_SUBMIT_INIT_CATEGORIES).size,
    );
  });

  it("refuses an unadmitted init category with its own error and passes every admitted one", () => {
    expect(() => rejectUnadmittedSubmitInitCategory("notACategory")).toThrow(
      `${UNADMITTED_SUBMISSION_ROUTE_ERROR_PREFIX}: submit-init fraudCategory=notACategory`,
    );
    for (const fraudCategory of ADMITTED_SUBMIT_INIT_CATEGORIES) {
      expect(() =>
        rejectUnadmittedSubmitInitCategory(fraudCategory),
      ).not.toThrow();
    }
  });

  it("rejects an unadmitted CLI command or init category before reading its blueprint", async () => {
    const previousArgv = process.argv;
    const missingFiles = [
      "--blueprint",
      "/nonexistent/blueprint.json",
      "--deployment-info",
      "/nonexistent/deployment-info.json",
    ];
    try {
      for (const command of ["submit-unknown-route", "remove-unknown-block"]) {
        process.argv = [
          "node",
          "midgard-fault-proofs",
          command,
          ...missingFiles,
        ];
        await expect(main()).rejects.toThrow(
          /Unknown command: (submit-unknown-route|remove-unknown-block)/,
        );
      }
    } finally {
      process.argv = previousArgv;
    }
    await expect(
      submitInitFromFiles({
        blueprintPath: "/nonexistent/blueprint.json",
        deploymentInfoPath: "/nonexistent/deployment-info.json",
        fraudCategory: "notACategory",
      } as never),
    ).rejects.toThrow(
      `${UNADMITTED_SUBMISSION_ROUTE_ERROR_PREFIX}: submit-init fraudCategory=notACategory`,
    );
  });

  it("routes every admitted CLI command past the gate to its own argument checks", async () => {
    const commands = [
      ...usage.matchAll(/midgard-fault-proofs ((submit-|remove-)[a-z0-9-]+)/g),
    ].map((match) => match[1]!);
    expect(commands.length).toBeGreaterThan(0);
    const previousArgv = process.argv;
    try {
      for (const command of commands) {
        process.argv = [
          "node",
          "midgard-fault-proofs",
          command,
          "--fraud-category",
          "transitionTrace",
        ];
        await expect(main()).rejects.toThrow(/^Missing required --/);
      }
    } finally {
      process.argv = previousArgv;
    }
  });
});
