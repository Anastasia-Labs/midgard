#!/usr/bin/env node

/**
 * midgard-node-tools: the e2e, stress, and acceptance tooling that drives a
 * Midgard node from the outside. It is a separate binary on purpose — none of
 * these commands belong in the operator's `dist/index.js` (AGENTS.md: demo and
 * benchmark behavior must be explicit, isolated, and unavailable by default).
 *
 * mg-sequencer is compiled into this bundle from source through its
 * `midgard-source` exports condition; the operator package publishes no
 * per-module dist for anything else to resolve.
 */

import { program } from "./index.cli.js";
import { registerCelestiaDevnetCommands } from "./index.commands-celestia-devnet.js";
import { registerE2eCommands } from "./index.commands-e2e.js";
import { registerStateCorrectionCommands } from "./index.commands-state-correction.js";
import { registerStressCorpusCommands } from "./index.commands-stress-corpus.js";
import { registerStressThroughputCommand } from "./index.commands-stress-throughput.js";
import { registerStressWalletConsolidateCommand } from "./index.commands-stress-wallet-consolidate.js";
import { registerStressWalletFanoutCommand } from "./index.commands-stress-wallet-fanout.js";
import { registerStressWalletFundingCommands } from "./index.commands-stress-wallet-funding.js";
import { registerStressWalletTerminalDrainCommand } from "./index.commands-stress-wallet-terminal-drain.js";
import { registerWalletsFundCommand } from "./index.commands-wallets-fund.js";

registerStressWalletFundingCommands(program);
registerStressWalletFanoutCommand(program);
registerStressWalletConsolidateCommand(program);
registerStressWalletTerminalDrainCommand(program);
registerStressCorpusCommands(program);
registerStressThroughputCommand(program);
registerE2eCommands(program);
registerStateCorrectionCommands(program);
registerCelestiaDevnetCommands(program);
registerWalletsFundCommand(program);

program.parse(process.argv);
