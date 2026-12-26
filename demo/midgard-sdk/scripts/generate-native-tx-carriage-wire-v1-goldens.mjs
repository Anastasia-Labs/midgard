#!/usr/bin/env node

/**
 * Produces the JSON golden vectors for the wire encodings of
 * `docs/spec/midgard-tx.md` §8.6 and §8.8 — the frozen `FieldCarriageV1` /
 * `FieldViewV1` sum types, the `FieldPreimageCertificateV1` manifest datum, and
 * the `FieldPreimageCertificateMintRedeemerV1` an off-chain minter emits.
 *
 * Emits `demo/midgard-sdk/tests/fixtures/native-tx-carriage-wire-v1.generated.json`,
 * recomputed by `tests/native-tx-carriage-wire-goldens.test.ts`.
 *
 * Vectors are regenerated, never hand-edited. Run with `--check` to assert the
 * checked-in artifact is exactly what the producers emit today.
 *
 * usage: node scripts/generate-native-tx-carriage-wire-v1-goldens.mjs [--check]
 */

import { buildGolden } from "./generate-native-tx-carriage-wire-v1-goldens.negative-vectors.mjs";
import {
  generatedJsonPath,
  writeOrCheck,
} from "./generate-native-tx-carriage-wire-v1-goldens.vectors.mjs";

writeOrCheck(generatedJsonPath, `${JSON.stringify(buildGolden(), null, 2)}\n`);
