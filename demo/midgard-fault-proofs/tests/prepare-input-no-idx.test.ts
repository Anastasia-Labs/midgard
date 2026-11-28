/**
 * `input-no-idx` (`nonExistentInputNoIndex`) off-chain surface.
 *
 * Covers family outputs 6-8 (`docs/spec/protocol-decisions.md#family-outputs`): a canonical evidence definition,
 * evidence built from retained public data through the evidence-source
 * API, resumable prepare tooling, a valid-block negative, and a complete-item
 * proof-fit measurement.
 */

import "./helpers/canonical-block-evidence-fixture.js";
import "./prepare-input-no-idx.make-native-tx.js";
import "./prepare-input-no-idx.input-no-idx-canonical-evidence.js";
import "./prepare-input-no-idx.input-no-idx-evidence-gates.js";
