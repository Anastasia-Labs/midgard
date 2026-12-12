// Each binary has one owner, even when it shares a directory with JavaScript.
export const NATIVE_RECIPES = {
  "@al-ft/midgard-mpf-native": {
    recipe: "native:build",
    output: "native/target/release/architecture-g-owner",
    tools: [
      ["cargo", "--version"],
      ["rustc", "--version"],
    ],
  },
  "@al-ft/midgard-validation": {
    recipe: "native:uplc:build",
    output: "native/uplc-evaluator/target/release/midgard-uplc-evaluator.node",
    tools: [
      ["cargo", "--version"],
      ["rustc", "--version"],
    ],
  },
  "@al-ft/midgard-mempool-native": {
    recipe: "native:build",
    output: "native/target/release/midgard-mempool-native.node",
    tools: [
      ["cargo", "--version"],
      ["rustc", "--version"],
    ],
  },
  "@al-ft/l1-node-transport": {
    recipe: "native:build",
    output: "dist/native/midgard-l1-node-transport",
    toolsDirectory: "native",
    tools: [["go", "version"]],
  },
};
