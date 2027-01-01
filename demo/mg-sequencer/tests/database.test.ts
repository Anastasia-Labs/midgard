import { registerAcceptEffectsTests } from "./database.test/acceptance.accept-effects.js";
import { registerAcceptWriteTests } from "./database.test/acceptance.accept-write.js";
import { registerRejectionTests } from "./database.test/acceptance.rejections.js";
import { registerSubmitAcceptanceTests } from "./database.test/acceptance.submit.js";
import { registerDatabaseSetup } from "./database.test/fixtures.environment.js";
import { registerInitializationTests } from "./database.test/initialization.js";

registerDatabaseSetup();
registerInitializationTests();
registerSubmitAcceptanceTests();
registerRejectionTests();
registerAcceptWriteTests();
registerAcceptEffectsTests();
