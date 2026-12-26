import { parseArgs } from "./bin.parse-args.js";
import { usage } from "./bin.parsed-args.js";
import {
  buildRemoveFraudulentBlockCliConfig,
  submitProviderArgs,
  writeJson,
} from "./bin.require-validation-one-step-cli-arguments.js";
import { inspectContractsFromFiles } from "./inspect-contracts.inspect-contracts-from-files.js";
import { prepareTransitionTraceFromDaEnvelope } from "./prepare-transition-trace.js";
import { submitRemoveFraudulentBlockFromFiles } from "./remove-fraudulent-block.submit-remove-fraudulent-block-from-files.js";
import { submitTransitionTraceProofFromCborFile } from "./submit-transition-trace-proof.js";
import { workflowReadinessReport } from "./workflow/cli.js";

export const main = async (): Promise<void> => {
  const args = parseArgs(process.argv);

  if (args.command === "workflow-readiness") {
    writeJson(
      workflowReadinessReport(
        args.fraudCategory === undefined ? undefined : [args.fraudCategory],
      ),
    );
    return;
  }

  // The retained DA envelope is authenticated against the committed header,
  // which must hash to the pinned header hash, before any proof artifact is
  // written.
  if (args.command === "prepare-transition-trace") {
    if (args.daPayloadEnvelopePath === undefined) {
      throw new Error(
        `Missing required --da-payload-envelope <path>.\n${usage}`,
      );
    }
    if (args.headerHash === undefined) {
      throw new Error(`Missing required --header-hash <hex>.\n${usage}`);
    }
    if (args.committedHeaderPath === undefined) {
      throw new Error(`Missing required --committed-header <path>.\n${usage}`);
    }
    writeJson(
      await prepareTransitionTraceFromDaEnvelope({
        daPayloadEnvelopePath: args.daPayloadEnvelopePath,
        headerHash: args.headerHash,
        committedHeaderPath: args.committedHeaderPath,
        ...(args.outputDir === undefined ? {} : { outputDir: args.outputDir }),
      }),
    );
    return;
  }

  if (args.blueprintPath === undefined) {
    throw new Error(`Missing required --blueprint <path>.\n${usage}`);
  }
  if (args.deploymentInfoPath === undefined) {
    throw new Error(`Missing required --deployment-info <path>.\n${usage}`);
  }
  const submitConfig = {
    blueprintPath: args.blueprintPath,
    deploymentInfoPath: args.deploymentInfoPath,
    ...submitProviderArgs(args),
  };

  if (args.command === "submit-transition-trace-proof") {
    if (args.threadOutRef === undefined) {
      throw new Error(
        `Missing required --thread-out-ref <txHash#outputIndex>.\n${usage}`,
      );
    }
    if (args.transitionFaultProofPath === undefined) {
      throw new Error(
        `Missing required --transition-fault-proof <path>.\n${usage}`,
      );
    }
    writeJson(
      await submitTransitionTraceProofFromCborFile({
        ...submitConfig,
        threadOutRef: args.threadOutRef,
        transitionFaultProofPath: args.transitionFaultProofPath,
        transitionL2ReplayPath: args.transitionL2ReplayPath,
        referenceInputOutRefs: args.referenceInputOutRefs,
        awaitConfirmation: args.awaitConfirmation,
      }),
    );
    return;
  }

  if (args.command === "remove-fraudulent-block") {
    const output = await submitRemoveFraudulentBlockFromFiles(
      buildRemoveFraudulentBlockCliConfig(args),
    );

    writeJson(output);
    return;
  }

  if (args.command === "inspect-contracts") {
    writeJson(
      await inspectContractsFromFiles({
        blueprintPath: submitConfig.blueprintPath,
        deploymentInfoPath: submitConfig.deploymentInfoPath,
        network: submitConfig.network,
      }),
    );
    return;
  }

  throw new Error(`Unknown command: ${String(args.command)}.\n${usage}`);
};
