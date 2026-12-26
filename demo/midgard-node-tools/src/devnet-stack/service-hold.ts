import { existsSync, rmSync } from "node:fs";
import { join } from "node:path";

import { writeDurableJson } from "./durable.js";

/**
 * A hold on one supervised service: while its record exists the service's
 * supervisor keeps it stopped, and starts it again once the record is gone.
 * It is how a caller outside the supervisor stops one service of several and
 * later starts it, including one that stopped itself with exit 0.
 */
const record = (pidDir: string, service: string) => {
  if (!/^[a-z0-9][a-z0-9-]*$/u.test(service))
    throw new Error("invalid service name for a hold record");
  return join(pidDir, "held", `${service}.json`);
};

export const serviceHeld = (pidDir: string, service: string): boolean =>
  existsSync(record(pidDir, service));

export const holdService = (pidDir: string, service: string): void =>
  writeDurableJson(record(pidDir, service), {
    service,
    heldAt: new Date().toISOString(),
  });

export const releaseService = (pidDir: string, service: string): void =>
  rmSync(record(pidDir, service), { force: true });
