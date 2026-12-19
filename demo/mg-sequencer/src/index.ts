#!/usr/bin/env node

// index.cli.js loads the runtime dotenv; it is imported (and so evaluated)
// before every command module.
import { program } from "./index.cli.js";
import { registerDaCommands } from "./index.commands-da.js";
import { registerDaBondCommands } from "./index.commands-da-bond.js";
import { registerDeployCommands } from "./index.commands-deploy.js";
import { registerNodeCommands } from "./index.commands-node.js";
import { registerOperatorCommands } from "./index.commands-operator.js";
import { registerReconcileCommands } from "./index.commands-reconcile.js";
import { registerReferenceScriptReclaimCommands } from "./index.commands-reference-script-reclaim.js";
import { registerReferenceScriptCommands } from "./index.commands-reference-scripts.js";
import { registerTeardownCommands } from "./index.commands-teardown.js";
import { registerUserEventCommands } from "./index.commands-user-events.js";

registerNodeCommands(program);
registerDeployCommands(program);
registerReferenceScriptCommands(program);
registerReferenceScriptReclaimCommands(program);
registerOperatorCommands(program);
registerUserEventCommands(program);
registerReconcileCommands(program);
registerDaCommands(program);
registerDaBondCommands(program);
registerTeardownCommands(program);

program.parse(process.argv);
