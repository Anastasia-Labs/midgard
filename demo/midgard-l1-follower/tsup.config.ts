import { defineConfig } from "tsup";

export default defineConfig({
  // node:sqlite requires its builtin prefix on the declared Node 24 toolchain.
  removeNodeProtocol: false,
});
