// Each binary has one owner, even when it shares a directory with JavaScript.
// `sources` are the package paths its bytes come from, besides the recipe text.
export const NATIVE_RECIPES = {
  "@al-ft/midgard-mpf-native": {
    recipe: "native:build",
    sources: ["native"],
    output: "native/target/release/architecture-g-owner",
    tools: [
      ["cargo", "--version"],
      ["rustc", "--version"],
    ],
  },
  "@al-ft/midgard-validation": {
    recipe: "native:uplc:build",
    sources: ["native", "scripts/build-native-uplc.mjs"],
    output: "native/uplc-evaluator/target/release/midgard-uplc-evaluator.node",
    tools: [
      ["cargo", "--version"],
      ["rustc", "--version"],
    ],
  },
  "@al-ft/l1-node-transport": {
    recipe: "native:build",
    sources: ["native"],
    output: "dist/native/midgard-l1-node-transport",
    toolsDirectory: "native",
    tools: [
      ["go", "version"],
      ["go", "env", "GOFLAGS", "CGO_ENABLED", "GOOS", "GOARCH"],
    ],
  },
};
