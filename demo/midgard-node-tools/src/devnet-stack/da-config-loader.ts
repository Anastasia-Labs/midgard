import { join } from "node:path";
import { pathToFileURL } from "node:url";

import type { CommitteeConfigModule } from "./da.js";
import type { Layout } from "./layout.js";

/**
 * The DA package's configuration parsers as its own processes run them: the
 * built distribution in the checkout, from the same build as the committee's
 * and the public reader's entry points. Kept in its own module so computed
 * `import()` stays isolated from `da.ts` during Vitest workspace bundling.
 */
export const loadCommitteeConfigModule = (
  layout: Layout,
): Promise<CommitteeConfigModule> =>
  import(
    pathToFileURL(join(layout.daRoot, "dist/config.js")).href
  ) as Promise<CommitteeConfigModule>;
