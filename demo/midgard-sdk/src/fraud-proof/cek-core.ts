import { aikenSerialisedPlutusDataCbor } from "@al-ft/midgard-core/plutus-data-cbor";
import { Constr, Data } from "@lucid-evolution/lucid";
import { blake2b } from "@noble/hashes/blake2.js";

export const hashCekCoreWitness = (witness: Data): string =>
  Buffer.from(
    blake2b(
      Buffer.from(aikenSerialisedPlutusDataCbor(Data.to(witness)), "hex"),
      { dkLen: 32 },
    ),
  ).toString("hex");

export const encodeCekCoreRedeemer = (
  inputIndex: bigint,
  outputIndex: bigint,
  evidence:
    | {
        readonly kind: "binder";
        readonly transition: Data;
        readonly step: Data;
      }
    | { readonly kind: "arm"; readonly witness: Data }
    | {
        readonly kind: "settle";
        readonly transition: Data;
        readonly witness: Data;
      },
): string => {
  const fields =
    evidence.kind === "binder"
      ? [evidence.transition, evidence.step]
      : evidence.kind === "settle"
        ? [evidence.transition, evidence.witness]
        : [evidence.witness];
  return Data.to(
    new Constr(1, [new Constr(0, [inputIndex, outputIndex, ...fields])]),
  );
};
