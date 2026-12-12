import { Effect } from "effect";

import { WriteBehind } from "./write-behind.service.js";

export const writeBehindFiber: Effect.Effect<void, never, WriteBehind> =
  Effect.gen(function* () {
    const service = yield* WriteBehind;
    yield* Effect.logInfo("📝 Write-behind writer fiber started.");
    yield* service.run;
  });
