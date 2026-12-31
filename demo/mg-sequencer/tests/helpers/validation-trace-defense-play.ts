import {
  falseClaimMaterial,
  openFalseClaim,
} from "@al-ft/midgard-fault-proofs/test-support/validation-trace-defender-scene";
import * as SDK from "@al-ft/midgard-sdk/da";
import { Data } from "@lucid-evolution/lucid";

import type { testDatabases } from "./l1-events-store.js";
import {
  type DefenseScene,
  openDefenseScene,
} from "./validation-trace-defense-scene.js";

/** The scene with a false claim opened on our passing block, followed; the
 * scene is pushed onto `opened` for the caller to close. */
export const openWithClaim = async (
  databases: ReturnType<typeof testDatabases>,
  opened: DefenseScene[],
): Promise<{
  s: DefenseScene;
  claim: Awaited<ReturnType<typeof openFalseClaim>>;
}> => {
  const s = await openDefenseScene(databases);
  opened.push(s);
  const claim = await openFalseClaim(
    s.scene,
    await falseClaimMaterial(s.scene),
    40,
  );
  await s.env.follow();
  return { s, claim };
};

/** The live case thread holding `unit`, or `undefined` once it is spent. */
export const threadOf = (s: DefenseScene, unit: string) => {
  const utxo = s.liveByUnit(unit);
  if (utxo === undefined) return undefined;
  const { data } = Data.from(utxo.datum!, SDK.CaseThreadDatum);
  return { utxo, thread: data! };
};

/** Our thread on the case `caseUnit` our Defend landed on. */
export const ourThreadUnit = async (s: DefenseScene, caseUnit: string) => {
  const [defended] = await s.scene.h.funderLucid.utxosByOutRef([
    { txHash: s.liveByUnit(caseUnit)!.txHash, outputIndex: 1 },
  ]);
  return Object.keys(defended!.assets).find((unit) => unit !== "lovelace")!;
};
