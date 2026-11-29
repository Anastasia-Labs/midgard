import { ledgerEd25519SignatureBackend } from "@al-ft/midgard-core";
import { expect, it, vi } from "vitest";

import { describeLedgerEd25519Differential } from "./ed25519-ledger-signature.differential.js";

/**
 * Where the native addon cannot load (no prebuilt binary for the platform,
 * or the package absent), Node falls back to libsodium compiled to
 * WebAssembly, with the same verdicts.
 */
vi.mock("../../midgard-core/node_modules/sodium-native", () => {
  throw new Error("no sodium-native prebuild for this platform");
});

describeLedgerEd25519Differential("webassembly");

it("reports why the native addon did not load", () => {
  expect(ledgerEd25519SignatureBackend()?.nativeUnavailable).toEqual(
    expect.any(String),
  );
});
