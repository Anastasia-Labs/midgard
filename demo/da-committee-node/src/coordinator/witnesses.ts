import { hexToBytes } from "../utils/hex.js";

export type ParsedSignatureWitness = {
  readonly signerIndex: number;
  readonly signatureHex: string;
  readonly witnessHex: string;
};

export const parseSignatureWitness = (
  witnessHex: string,
): ParsedSignatureWitness => {
  const witness = hexToBytes(witnessHex, "signature witness", 65);
  return {
    signerIndex: witness[0]!,
    signatureHex: witness.subarray(1).toString("hex"),
    witnessHex: witness.toString("hex"),
  };
};
