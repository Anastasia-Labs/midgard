import { readFileSync } from "node:fs";
import { resolve } from "node:path";
import { pathToFileURL } from "node:url";

export const workerEntry = pathToFileURL(resolve("dist/validation.js"));

const alwaysSucceedsBlueprint = JSON.parse(
  readFileSync(resolve("blueprints/always-succeeds/plutus.json"), "utf8"),
) as {
  readonly validators: readonly {
    readonly title: string;
    readonly compiledCode: string;
  }[];
};

export const alwaysSucceedsScriptBytes = Buffer.from(
  alwaysSucceedsBlueprint.validators.find(
    (validator) => validator.title === "midgard.deposit_spend.else",
  )?.compiledCode ?? "",
  "hex",
);
