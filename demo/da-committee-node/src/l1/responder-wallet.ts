import { readFile } from "node:fs/promises";

import type { LucidEvolution } from "@lucid-evolution/lucid";

export type ResponderCredential =
  | { readonly kind: "seed"; readonly value: string }
  | { readonly kind: "private_key"; readonly value: string };

/**
 * Selects the wallet `keySource` names, with no UTxO pin: the wallet's reads
 * and its signing see the provider's live UTxOs.
 */
export const selectL1KeySourceWallet = async (
  lucid: Pick<LucidEvolution, "selectWallet">,
  keySource: string,
): Promise<ResponderCredential> => {
  const credential = await readResponderKeySource(keySource);
  if (credential.kind === "seed") {
    lucid.selectWallet.fromSeed(credential.value);
  } else {
    lucid.selectWallet.fromPrivateKey(credential.value as never);
  }
  return credential;
};

export const readResponderKeySource = async (
  source: string,
): Promise<ResponderCredential> => {
  const trimmed = source.trim();
  if (trimmed.startsWith("file:")) {
    const fromFile = (
      await readFile(trimmed.slice("file:".length), "utf8")
    ).trim();
    return parseInlineCredential(fromFile);
  }
  return parseInlineCredential(trimmed);
};

const parseInlineCredential = (value: string): ResponderCredential => {
  if (value.startsWith("seed:")) {
    return requiredCredential("seed", value.slice("seed:".length));
  }
  if (value.startsWith("mnemonic:")) {
    return requiredCredential("seed", value.slice("mnemonic:".length));
  }
  if (value.startsWith("private-key:")) {
    return requiredCredential(
      "private_key",
      value.slice("private-key:".length),
    );
  }
  if (value.startsWith("privateKey:")) {
    return requiredCredential("private_key", value.slice("privateKey:".length));
  }
  if (value.trim().split(/\s+/).length >= 12) {
    return requiredCredential("seed", value);
  }
  return requiredCredential("private_key", value);
};

const requiredCredential = <Kind extends ResponderCredential["kind"]>(
  kind: Kind,
  value: string,
): Extract<ResponderCredential, { readonly kind: Kind }> => {
  const trimmed = value.trim();
  if (trimmed === "") {
    throw new Error("Availability submitter key source is empty");
  }
  return { kind, value: trimmed } as Extract<
    ResponderCredential,
    { readonly kind: Kind }
  >;
};
