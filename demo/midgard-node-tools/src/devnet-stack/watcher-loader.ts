import { join } from "node:path";
import { pathToFileURL } from "node:url";

import type { Layout } from "./layout.js";
import type { WatcherModule } from "./watcher-release.js";

/**
 * The watcher package as its own processes run it: the built distribution in
 * the checkout, not a copy bundled into this controller. Kept in its own
 * module so computed `import()` stays isolated from `watcher-release.ts`
 * during Vitest workspace bundling.
 */
export const loadWatcherModule = (layout: Layout): Promise<WatcherModule> =>
  import(
    pathToFileURL(join(layout.watcherRoot, "dist/index.js")).href
  ) as Promise<WatcherModule>;
