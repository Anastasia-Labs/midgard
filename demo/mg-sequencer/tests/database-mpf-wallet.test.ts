import { registerDatabaseSetup } from "./database.test/fixtures.environment.js";
import { registerMpfTests } from "./database.test/mpf.js";
import { registerWalletViewTests } from "./database.test/wallet-view.js";
import { registerWithdrawalRecoveryTests } from "./database.test/withdrawal-recovery.js";

registerDatabaseSetup();
registerMpfTests();
registerWalletViewTests();
registerWithdrawalRecoveryTests();
