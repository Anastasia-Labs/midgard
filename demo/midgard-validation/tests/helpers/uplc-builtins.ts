import {
  type MidgardCekBuiltinName,
  midgardCekBuiltinTagOfName,
} from "../../src/cek-builtin.cardano-tags.js";
import { midgardCekBuiltinForceCount } from "../../src/cek-machine.js";
import { Builtin, Force, type UPLCTerm } from "../../src/uplc-term.js";

/**
 * Midgard's builtin terms by name, for tests that build terms by hand. The
 * names are the textual UPLC names aiken reads; the term holds Cardano's tag
 * for that builtin, as every Midgard term does.
 */
export type BuiltinName = MidgardCekBuiltinName;

/** A fresh builtin term for the builtin `name`. */
export const builtin = (name: BuiltinName): Builtin =>
  new Builtin(midgardCekBuiltinTagOfName(name));

/** A fresh builtin term for `name`, with all of its forces applied. */
export const forcedBuiltin = (name: BuiltinName): UPLCTerm => {
  const tag = midgardCekBuiltinTagOfName(name);
  let term: UPLCTerm = new Builtin(tag);
  for (
    let force = 0n;
    force < midgardCekBuiltinForceCount(BigInt(tag));
    force += 1n
  ) {
    term = new Force(term);
  }
  return term;
};
