import type { DirectScriptMaterial } from "./material.js";
import { directSpendInputAt } from "./purposes.js";

/** The spent item at canonical spend rank `index`, its raw field position,
 * and its predecessor descriptor with that descriptor's ledger membership.
 * `null` past the spend count. */
export const directSpendEvidence = async (
  material: DirectScriptMaterial,
  index: bigint,
) => {
  const selected = directSpendInputAt(material, index);
  if (selected === null) return null;
  const input = material.resolvedInputs.byKey.get(
    selected.item.toString("hex"),
  );
  if (input === undefined)
    throw new Error("claimed purpose evidence: spent descriptor absent");
  return {
    item: selected.item,
    rawItemIndex: BigInt(selected.rawItemIndex),
    descriptorCbor: input.leaf.toString("hex"),
    proof: await material.resolvedInputs.proof(selected.item),
  };
};
