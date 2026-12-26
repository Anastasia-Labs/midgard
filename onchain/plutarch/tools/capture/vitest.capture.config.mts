/**
 * The fault-proof suite's own Vitest config with one more setup file: the
 * capture hook. Run from demo/midgard-fault-proofs with `--config <this file>
 * --root .` so the suite's relative paths resolve as they do for its own
 * config. Nothing in the suite is edited.
 */
import { fileURLToPath } from "node:url";

import base from "../repo/demo/midgard-fault-proofs/vitest.config.ts";

const captureSetup = fileURLToPath(
  new URL("./capture-setup.ts", import.meta.url),
);

export default {
  ...base,
  test: {
    ...base.test,
    setupFiles: [...(base.test?.setupFiles ?? []), captureSetup],
  },
};
