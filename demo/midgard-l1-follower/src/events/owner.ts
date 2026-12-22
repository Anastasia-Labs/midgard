/**
 * Whose an event is on L2, in the event's own Plutus bytes: the address a
 * deposit pays, or the key hash that signed a withdrawal. Stored with the
 * event, so one person's events are an indexed read.
 */
import {
  decodeMidgardAddressText,
  type MidgardCredential,
} from "@al-ft/midgard-core/codec";
import { plutusConstrFieldCbor } from "@al-ft/midgard-core/plutus-data-cbor";
import * as SDK from "@al-ft/midgard-sdk/core";
import { Data } from "@lucid-evolution/lucid";

import type { EventKind } from "./config.js";

/**
 * The owner of the event with this info, or null when its fields do not name
 * one. Anyone can name another person's key in a withdrawal order, so an order
 * that key did not sign has no owner. The caller has awaited
 * `ledgerEd25519SignatureReady()`.
 */
export const eventOwner = (
  kind: EventKind,
  infoCbor: string,
): Buffer | null => {
  let owner: string;
  let signed: Parameters<typeof SDK.verifyWithdrawalSignatureCbor> | undefined;
  try {
    if (kind === "deposit") {
      owner = plutusConstrFieldCbor(infoCbor, [0]);
    } else {
      const { body, signature } = Data.from(infoCbor, SDK.WithdrawalInfo);
      owner = plutusConstrFieldCbor(infoCbor, [0, 1]);
      signed = [plutusConstrFieldCbor(infoCbor, [0]), signature, body.l2_owner];
    }
  } catch {
    return null;
  }
  return signed === undefined ||
    SDK.verifyWithdrawalSignatureCbor(...signed).valid
    ? Buffer.from(owner, "hex")
    : null;
};

const credentialData = ({ kind, hash }: MidgardCredential) =>
  kind === "PubKey"
    ? { PublicKeyCredential: [hash.toString("hex")] as [string] }
    : { ScriptCredential: [hash.toString("hex")] as [string] };

/** What `eventOwner` gives for the events of this L2 address; null when it can have none. */
export const eventOwnerOfAddress = (
  kind: EventKind,
  address: string,
): Buffer | null => {
  const { paymentCredential, stakeCredential } =
    decodeMidgardAddressText(address);
  if (kind === "withdrawal") {
    return paymentCredential.kind === "PubKey"
      ? Buffer.from(Data.to(paymentCredential.hash.toString("hex")), "hex")
      : null;
  }
  const data: SDK.AddressData = {
    paymentCredential: credentialData(paymentCredential),
    stakeCredential:
      stakeCredential === undefined
        ? null
        : { Inline: [credentialData(stakeCredential)] },
  };
  return Buffer.from(Data.to(data, SDK.AddressData), "hex");
};
