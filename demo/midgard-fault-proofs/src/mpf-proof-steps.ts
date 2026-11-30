import { Proof as MpfProof } from "@aiken-lang/merkle-patricia-forestry";
import * as SDK from "@al-ft/midgard-sdk/core";

/** An SDK membership proof as the step JSON `MpfProof.fromJSON` reads. */
export const proofSteps = (proof: SDK.Proof) =>
  proof.map((step) => {
    if ("Branch" in step)
      return {
        type: "branch" as const,
        skip: Number(step.Branch.skip),
        neighbors: step.Branch.neighbors,
      };
    if ("Fork" in step)
      return {
        type: "fork" as const,
        skip: Number(step.Fork.skip),
        neighbor: {
          nibble: Number(step.Fork.neighbor.nibble),
          prefix: step.Fork.neighbor.prefix,
          root: step.Fork.neighbor.root,
        },
      };
    return {
      type: "leaf" as const,
      skip: Number(step.Leaf.skip),
      neighbor: { key: step.Leaf.key, value: step.Leaf.value },
    };
  });

/** Throws unless `proof` opens `key` (with `value`) to `root`; `label` names
 * the proof in the error. */
export const verifyMpf = ({
  root,
  key,
  value,
  proof,
  membership,
  label,
}: {
  readonly root: string;
  readonly key: Buffer;
  readonly value?: Buffer;
  readonly proof: SDK.Proof;
  readonly membership: boolean;
  readonly label: string;
}): void => {
  const actual = MpfProof.fromJSON(key, value, proofSteps(proof)).verify(
    membership,
  );
  const actualHex =
    actual === null
      ? SDK.EMPTY_MERKLE_TREE_ROOT
      : Buffer.from(actual).toString("hex");
  if (actualHex !== root) {
    throw new Error(`${label} does not open its authenticated MPF root`);
  }
};
