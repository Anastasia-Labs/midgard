import { it, vi } from "vitest";

import {
  landAndMergeLostCommit,
  submitWithLostResponse,
} from "./helpers/commit-response-loss.js";
import { openProductionLifecycle } from "./helpers/production-lifecycle.js";

/** The provider accepts the real, locally evaluated commitment before its
 * response is lost. Network ancestry remains the harness's synthetic transport;
 * this case does not simulate restart or a state-queue pointer continuation. */
it("retains the exact durable signed commitment after an accepted submission loses its response, then applies it at landing and merges it", async () => {
  const h = await openProductionLifecycle();
  try {
    const commit = await submitWithLostResponse(h);
    await landAndMergeLostCommit(h, commit);
  } finally {
    try {
      await h.close();
    } finally {
      vi.useRealTimers();
    }
  }
});
