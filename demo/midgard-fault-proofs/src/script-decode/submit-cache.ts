/** Pure CML/Lucid lookup caches and ex-unit measurement for script-decode
 * transaction building, avoiding repeated script hashing and reward-address
 * derivation across hundreds of Walks. */
import {
  CML,
  type Network,
  type Script,
  validatorToRewardAddress,
  validatorToScriptHash,
} from "@lucid-evolution/lucid";

import type { ScriptDecodeExUnits } from "./submit.js";

const scriptHashCache = new WeakMap<Script, string>();
const rewardAddressCache = new WeakMap<Script, Map<Network, string>>();

export const cachedScriptHash = (script: Script): string => {
  let hash = scriptHashCache.get(script);
  if (hash === undefined) {
    hash = validatorToScriptHash(script);
    scriptHashCache.set(script, hash);
  }
  return hash;
};

export const cachedRewardAddress = (
  network: Network,
  script: Script,
): string => {
  let byNet = rewardAddressCache.get(script);
  let address = byNet?.get(network);
  if (address === undefined) {
    address = validatorToRewardAddress(network, script);
    if (byNet === undefined) {
      byNet = new Map();
      rewardAddressCache.set(script, byNet);
    }
    byNet.set(network, address);
  }
  return address;
};

export const transactionExUnits = (txCbor: string): ScriptDecodeExUnits => {
  const transaction = CML.Transaction.from_cbor_hex(txCbor);
  const witnessSet = transaction.witness_set();
  const redeemers = witnessSet.redeemers();
  const flat = redeemers?.to_flat_format();
  try {
    let mem = 0n;
    let steps = 0n;
    for (let index = 0; index < (flat?.len() ?? 0); index += 1) {
      const redeemer = flat!.get(index);
      const exUnits = redeemer.ex_units();
      mem += exUnits.mem();
      steps += exUnits.steps();
      exUnits.free();
      redeemer.free();
    }
    return { mem, steps };
  } finally {
    flat?.free();
    redeemers?.free();
    witnessSet.free();
    transaction.free();
  }
};
