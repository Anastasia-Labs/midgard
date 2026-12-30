import { registerDatabaseSetup } from "./database.test/fixtures.environment.js";
import { registerHistoryTests } from "./database.test/history.js";
import { registerLedgerTests } from "./database.test/ledger.js";

registerDatabaseSetup();
registerLedgerTests();
registerHistoryTests();
