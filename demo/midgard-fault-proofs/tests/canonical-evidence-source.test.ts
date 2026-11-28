/**
 * Canonical evidence-source API.
 *
 * Builders consume verified `DaPayloadV1`/proof bundles and authenticated L1
 * observations, not operator-private REST/DB/files except labelled
 * diagnostics.
 *
 * Positive coverage proves builders reach proof material from DA + L1 only.
 * Negative coverage proves every other input path is refused: prohibited trust
 * classes, unknown classes, diagnostic records, unauthenticated observations,
 * mutated payloads, foreign headers, and valid blocks with no violation.
 */

import "./helpers/canonical-block-evidence-fixture.js";
import "./canonical-evidence-source.provenance-admission.js";
import "./canonical-evidence-source.canonical-block-evidence.js";
import "./canonical-evidence-source.canonical-evidence-builders.js";
import "./canonical-evidence-source.labelled-diagnostics.js";
