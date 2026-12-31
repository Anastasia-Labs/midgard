import { encodeMidgardFieldPreimage } from "@al-ft/midgard-core";

import { sizedMidgardFieldEnvelope } from "../../src/fraud-proof/committed-field-shape.js";

export type Construction =
  | { readonly kind: "literal"; readonly hex: string }
  | { readonly kind: "envelope"; readonly items: readonly string[] }
  | {
      readonly kind: "sized";
      readonly totalLength: number;
      readonly fill: number;
    };

/** The same three constructions the generator and the Aiken golden build. */
export const buildPreimage = (construction: Construction): Buffer => {
  if (construction.kind === "literal") {
    return Buffer.from(construction.hex, "hex");
  }
  if (construction.kind === "envelope") {
    return encodeMidgardFieldPreimage(
      construction.items.map((item) => Buffer.from(item, "hex")),
    );
  }
  return sizedMidgardFieldEnvelope(construction.totalLength, construction.fill);
};
