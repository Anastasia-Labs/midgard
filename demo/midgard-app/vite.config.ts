import { fileURLToPath } from "node:url";

import react from "@vitejs/plugin-react";
import { defineConfig, type PluginOption } from "vite";
import wasm from "vite-plugin-wasm";

// The package declares its CommonJS shape, but Node loads its module build.
const webAssembly = wasm as unknown as () => PluginOption;

export default defineConfig({
  plugins: [react(), webAssembly()],
  resolve: {
    alias: [
      {
        find: /^node:(crypto|util|zlib)$/u,
        replacement: fileURLToPath(
          new URL("src/web/node-builtins.ts", import.meta.url),
        ),
      },
    ],
  },
  build: {
    outDir: "dist/site",
    // The transaction library's WebAssembly loads with top-level await.
    target: "es2022",
    // The content security policy allows no data: fonts or scripts.
    assetsInlineLimit: 0,
    // The transaction library is one large chunk, loaded only when needed.
    chunkSizeWarningLimit: 4_000,
  },
});
