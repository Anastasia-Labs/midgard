import {
  packageByName,
  inputIdentity,
  atomicJson,
  runtimeBuildClosure,
  buildOutputIdentity,
} from "./files.mjs";
import { realpathSync } from "node:fs";
import { withResource } from "./resources.mjs";
import { checkBuild, buildPackage, runDirectory } from "./build.mjs";
import { writeReceipt } from "./receipts.mjs";
import { probeInstalledPackage } from "./installed-boundary.mjs";

export const checkBoundaries = async (
  root,
  name,
  { signal, env = process.env } = {},
) =>
  withResource(
    `workspace:${realpathSync(root)}`,
    async (ownedEnv) => {
      const pkg = packageByName(root, name);
      if (checkBuild(root, name).status !== "fresh") {
        const built = await buildPackage(root, name, { signal, env: ownedEnv });
        if (built.exitCode !== 0) return built;
      }
      const directory = runDirectory();
      const before = inputIdentity(root, name);
      const artifacts = runtimeBuildClosure(root, name).map((entry) => ({
        name: entry.name,
        outputs: buildOutputIdentity(root, entry),
      }));
      const installed = await probeInstalledPackage({
        root,
        pkg,
        directory,
        env: ownedEnv,
        signal,
      });
      const receipt = writeReceipt({
        root,
        pkg,
        directory,
        kind: "boundary",
        before,
        after: inputIdentity(root, name),
        steps: installed.steps,
      });
      receipt.artifacts = artifacts;
      receipt.evidenceFiles = installed.evidenceFiles;
      receipt.surfaces = installed.surfaces;
      if (installed.reason) {
        receipt.status = "failed";
        receipt.exitCode = 1;
        receipt.reason = installed.reason;
      }
      if (
        artifacts.some(
          ({ name, outputs }) =>
            outputs.sha256 !==
            buildOutputIdentity(root, packageByName(root, name)).sha256,
        )
      ) {
        receipt.status = "failed";
        receipt.exitCode = 1;
        receipt.reason = "compiled artifacts changed during boundary execution";
      }
      atomicJson(receipt.path, receipt);
      return receipt;
    },
    { signal, env },
  );
