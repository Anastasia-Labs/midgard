import type * as SDK from "@al-ft/midgard-sdk/core";

import {
  buildCountedRoot,
  keyValuePhasProof,
} from "../../src/transition-trace/phas.js";

export const membership = async <K, V>(
  domain: SDK.RootDomain,
  key: K,
  value: V,
  keyCbor: string,
  valueCbor: string,
): Promise<SDK.RootMembershipProof<K, V>> => {
  const keyBytes = Buffer.from(keyCbor, "hex");
  const valueBytes = Buffer.from(valueCbor, "hex");
  const root = await buildCountedRoot(domain, [
    { key: keyBytes, value: valueBytes },
  ]);
  return {
    domain,
    root: root.root,
    phas_root: root.phasRoot,
    count: 1n,
    key,
    value,
    proof: await keyValuePhasProof(
      { ...root, root: root.phasRoot },
      keyBytes,
      valueBytes,
    ),
  };
};
