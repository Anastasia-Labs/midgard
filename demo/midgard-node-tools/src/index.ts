#!/usr/bin/env node

/**
 * midgard-node-tools: the e2e, stress, and acceptance tooling that drives a
 * Midgard node from the outside. It is a separate binary on purpose — none of
 * these commands belong in the operator's `dist/index.js` (AGENTS.md: demo and
 * benchmark behavior must be explicit, isolated, and unavailable by default).
 *
 * midgard-node is compiled into this bundle from source through its
 * `midgard-source` exports condition; the operator package publishes no
 * per-module dist for anything else to resolve.
 */

import "midgard-node/commands/cli-runtime";
import "midgard-node/commands/submit-l2-transfer";
import "midgard-node/transactions/reference-scripts";
import "./commands/e2e-finalize-summary.js";
import "./commands/stress-corpus-generate.js";
import "./index.registration.js";
import "./index.registration-2.js";
import "./index.registration-3.js";
import "./index.registration-4.js";
import "./index.registration-5.js";
import "./index.registration-6.js";
import "./index.registration-7.js";
import "./index.registration-8.js";
