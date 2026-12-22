import {
  decodeMidgardAddressText,
  encodeMidgardAddressText,
  midgardAddressFromText,
} from "@al-ft/midgard-core/codec";

import { UserError } from "../user-error.js";

export type Recipient = {
  readonly address: string;
  /** Hash of the key or program that controls it. */
  readonly ownerHash: string;
  /** True for the kind of address this site opens; false for an address made
   * by a Cardano wallet or a program, whose owner cannot spend here. */
  readonly opensHere: boolean;
};

export const readRecipient = (text: string): Recipient => {
  const typed = text.trim();
  if (typed === "") throw new UserError("Enter an address.");
  try {
    const decoded = decodeMidgardAddressText(typed);
    if (decoded.networkId === 0)
      return {
        address: encodeMidgardAddressText(midgardAddressFromText(typed)),
        ownerHash: decoded.paymentCredential.hash.toString("hex"),
        opensHere:
          decoded.paymentCredential.kind === "PubKey" &&
          decoded.stakeCredential === undefined &&
          !decoded.protected,
      };
  } catch {
    // Not an address: the same answer.
  }
  throw new UserError(
    "That is not a test network address. It starts with addr_test1.",
  );
};
