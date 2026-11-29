/**
 * Runtime entrypoint for the long-running midgard node process.
 * This module wires startup invariants, the HTTP server, and background fibers,
 * but should stay free of endpoint logic and other domain-specific details.
 */

import "../da/libp2p-producer.run-da-libp2p-preflight.js";
import "../da/libp2p-producer.probe-da-envelope-capabilities.js";
import "../da/startup.js";
import "../fibers/admission-backlog-gauge.js";
import "../fibers/tx-queue-processor.tx-queue-processor-drain-once.js";
import "../fibers/settlement.js";
import "../services/native-mpf-startup.js";
import "../services/settlement.reconcile-attempt.js";
import "../workers/commit-block-header/da-payload-backfill.js";
import "./http/router.js";
import "./listen-startup.ensure-protocol-initialized-on-startup.js";
import "./listen.retained-payload-server-thread.js";
import "./listen.run-node.js";
export { runNode } from "./listen.run-node.js";
