import { defineConfig } from "tsup";

export default defineConfig({
  // Named entries keep the output flat: `resolveWorkerEntry` looks for the
  // corpus worker next to the CLI bundle, exactly as mg-sequencer lays out
  // its own workers.
  entry: {
    index: "src/index.ts",
    "devnet-stack": "src/devnet-stack.ts",
    "corpus-chain-builder": "src/workers/corpus-chain-builder.ts",
    // Loaded with `node --import` by node commands run against a public node.
    "node-tls-preload": "src/node-tls-preload.ts",
    // Run alone in the public stack's transfer-check container.
    "transfer-check": "src/transfer-check.main.ts",
  },
  format: ["esm"],
  // Self-contained bundles, one per entry: the worker is spawned by path and
  // must not depend on a sibling chunk (mg-sequencer builds its workers the
  // same way, one tsup invocation per entry set).
  splitting: false,
  minify: true,
  sourcemap: true,
  clean: true,
  // mg-sequencer is consumed from source: its exports map carries only the
  // `midgard-source` condition, so the tooling bundle inlines the operator
  // modules it drives and the operator package never grows a per-module dist
  // for anyone to resolve. Every other dependency stays external and resolves
  // from this package's own node_modules at runtime.
  noExternal: [/^mg-sequencer(\/|$)/],
  // Recorder callbacks and public receipt readers must share watcher WeakMaps.
  // The fake node transport names its own module file in the sidecars it
  // writes, so compiled test probes must load it from the package.
  external: [/^mg-challenger(\/|$)/, /^@al-ft\/l1-node-transport(\/|$)/],
  esbuildOptions(options) {
    options.conditions = [...(options.conditions ?? []), "midgard-source"];
    options.loader = {
      ...(options.loader ?? {}),
      ".sql": "text",
    };
  },
});
