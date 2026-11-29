/** The script purposes a direct purpose leaf carries, as the purpose phase
 * walks them: every purpose whose credential is a script and whose
 * membership the bound source can show. */
import {
  decodeMidgardAddressBytes,
  decodeMidgardLedgerOutputCommitment,
  decodeMidgardMintPolicyItem,
  decodeMidgardVersionedScriptEnvelope,
} from "@al-ft/midgard-core";
import type * as SDK from "@al-ft/midgard-sdk/fraud-proof";

import type { DirectScriptMaterial } from "../direct-script-derivation/material.js";
import {
  directOutputAddress,
  directPurposeAt,
  directReceiveCredentials,
  directSpendInputAt,
} from "../direct-script-derivation/purposes.js";

type Coordinate = SDK.DirectPurposeCoordinate;

/** Whether the spend at canonical rank `index` has a predecessor descriptor;
 * without one no purpose or membership can be shown for it. */
export const directPurposeSpendDescriptorPresent = (
  material: DirectScriptMaterial,
  index: bigint,
): boolean => {
  const spend = directSpendInputAt(material, index);
  return (
    spend !== null &&
    material.resolvedInputs.byKey.has(spend.item.toString("hex"))
  );
};

/** Whether every spent and referenced input has a predecessor descriptor;
 * a leaf with an unresolved one is convicted by the input families, and no
 * source index can be built for it. */
export const directPurposeInputDescriptorsPresent = (
  material: DirectScriptMaterial,
): boolean =>
  [...material.fields[0]!, ...material.fields[1]!].every((key) =>
    material.resolvedInputs.byKey.has(key.toString("hex")),
  );

const coordinates = (kind: bigint, count: number): Coordinate[] =>
  Array.from({ length: count }, (_, index) => ({
    kind,
    index: BigInt(index),
  }));

/** Every script purpose the leaf carries, observers first, then mints,
 * receives and spends; key-locked spends and spends with no predecessor
 * descriptor carry none. */
export const directPurposeScriptPurposes = (
  material: DirectScriptMaterial,
): readonly SDK.DirectPurpose[] =>
  [
    ...coordinates(2n, material.fields[3]!.length),
    ...coordinates(1n, material.fields[5]!.length),
    ...coordinates(3n, directReceiveCredentials(material.fields[2]!).length),
    ...coordinates(0n, material.fields[0]!.length).filter(({ index }) =>
      directPurposeSpendDescriptorPresent(material, index),
    ),
  ].flatMap((coordinate) => directPurposeAt(material, coordinate) ?? []);

/** A spent ledger value, mint item or output not in the shape the walk
 * reads; a decoding or canonicality phase refuses it first. */
class UnreadableItem extends Error {}

/** `decode` over one committed item, refused as unreadable when it does not
 * decode. */
const readItem = <T>(decode: () => T): T => {
  try {
    return decode();
  } catch (error) {
    throw new UnreadableItem(String(error));
  }
};

/** The script hash of every purpose the walk resolves, in walk order: spends
 * with a script credential, mint policies, required observers, then
 * protected-script receive outputs. `null` when a spent input has no
 * predecessor descriptor, which the walk cannot show, or when a spent ledger
 * value, mint item or output does not decode, which makes an earlier phase
 * the first fault. */
export const purposeScriptHashes = (
  material: DirectScriptMaterial,
): readonly string[] | null => {
  const spends: string[] = [];
  try {
    for (const item of material.fields[0]!) {
      const leaf = material.resolvedInputs.byKey.get(
        item.toString("hex"),
      )?.leaf;
      if (leaf === undefined) return null;
      const credential = readItem(
        () =>
          decodeMidgardAddressBytes(
            decodeMidgardLedgerOutputCommitment(leaf).address,
          ).paymentCredential,
      );
      if (credential.kind === "Script")
        spends.push(credential.hash.toString("hex"));
    }
    return [
      ...spends,
      ...material.fields[5]!.map((item) =>
        Buffer.from(
          readItem(() => decodeMidgardMintPolicyItem(item)).policyId,
        ).toString("hex"),
      ),
      ...material.fields[3]!.map((item) => item.toString("hex")),
      ...material.fields[2]!.flatMap((item) => {
        const address = readItem(() => directOutputAddress(item));
        return address.protected && address.paymentCredential.kind === "Script"
          ? [address.paymentCredential.hash.toString("hex")]
          : [];
      }),
    ];
  } catch (error) {
    if (error instanceof UnreadableItem) return null;
    throw error;
  }
};

/** Whether every field-6 item carries a versioned script envelope; the
 * source walk refuses a binding whose witness field does not. */
export const witnessesDecode = (material: DirectScriptMaterial): boolean =>
  material.fields[6]!.every((item) => {
    try {
      decodeMidgardVersionedScriptEnvelope(item);
      return true;
    } catch {
      return false;
    }
  });
