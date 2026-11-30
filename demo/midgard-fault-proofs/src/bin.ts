#!/usr/bin/env node

import { isCliEntrypoint } from "./bin.require-validation-one-step-cli-arguments.js";
import { runFaultProofsCli } from "./bin.run-cli.js";

if (
  isCliEntrypoint({ moduleUrl: import.meta.url, argvPath: process.argv[1] })
) {
  void runFaultProofsCli().then((code) => {
    if (code !== 0) process.exitCode = code;
  });
}
export { main } from "./bin.main.js";
export { parseArgs } from "./bin.parse-args.js";
export { type ParsedArgs, parseFraudCategory } from "./bin.parsed-args.js";
export {
  buildRemoveFraudulentBlockCliConfig,
  buildRemoveUnattestedBlockCliConfig,
  isCliEntrypoint,
} from "./bin.require-validation-one-step-cli-arguments.js";
