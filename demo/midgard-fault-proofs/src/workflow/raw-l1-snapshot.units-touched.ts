import { CML } from "@lucid-evolution/lucid";

import type { FraudProofRawL1Transaction } from "./raw-l1-snapshot.compute-fraud-proof-raw-l1-snapshot-evidence-digest.js";

/** Adds `sign` times each non-zero quantity `bundle` holds to `found`. */
const addUnits = (
  bundle: CML.MultiAsset | CML.Mint,
  found: Map<string, bigint>,
  sign: 1n | -1n,
): void => {
  const policies = bundle.keys();
  for (let at = 0; at < policies.len(); at += 1) {
    const policy = policies.get(at);
    const policyHex = policy.to_hex();
    const assets = bundle.get_assets(policy)!;
    const names = assets.keys();
    for (let index = 0; index < names.len(); index += 1) {
      const name = names.get(index);
      const quantity = assets.get(name) ?? 0n;
      if (quantity !== 0n) {
        const unit = policyHex + name.to_hex();
        found.set(unit, (found.get(unit) ?? 0n) + sign * quantity);
      }
      name.free();
    }
    names.free();
    assets.free();
    policy.free();
  }
  policies.free();
};

/** Adds `sign` times what `output` holds to `found`, and frees it: the
 * outputs a history spends can carry datums of hundreds of kilobytes. */
const addUnitsHeld = (
  output: CML.TransactionOutput,
  found: Map<string, bigint>,
  sign: 1n | -1n,
): void => {
  const value = output.amount();
  const assets = value.multi_asset();
  try {
    addUnits(assets, found, sign);
  } finally {
    assets.free();
    value.free();
    output.free();
  }
};

/** The units the output `outputCbor` holds, with how much of each. */
export const unitsHeldBy = (
  outputCbor: string,
): ReadonlyMap<string, bigint> => {
  const found = new Map<string, bigint>();
  addUnitsHeld(CML.TransactionOutput.from_cbor_hex(outputCbor), found, 1n);
  return found;
};

/** The out-refs of a body's input or reference-input set, which it frees. */
export const inputOutRefs = (
  inputs: CML.TransactionInputList | undefined,
): readonly string[] => {
  if (inputs === undefined) return [];
  try {
    return Array.from({ length: inputs.len() }, (_, index) => {
      const input = inputs.get(index);
      const hash = input.transaction_id();
      try {
        return `${hash.to_hex()}#${input.index().toString()}`;
      } finally {
        hash.free();
        input.free();
      }
    });
  } finally {
    inputs.free();
  }
};

/** The facts derived from admitted transactions' bytes, each by the
 * admitted object. */
const facts: WeakMap<object, unknown>[] = [];

/**
 * `derive` over a transaction's bytes, run once per admitted transaction. A
 * capture holds the whole history of each unit it names and a transaction's
 * bytes never change, so what is derived from them is kept by the admitted
 * object and carried to the object the next admission makes of the same
 * bytes (`carryAdmittedFacts`): a long history is decoded once, not once
 * per capture.
 */
export const admittedFact = <Transaction extends object, Fact>(
  derive: (transaction: Transaction) => Fact,
): ((transaction: Transaction) => Fact) => {
  const known = new WeakMap<object, Fact>();
  facts.push(known);
  return (transaction) => {
    if (known.has(transaction)) return known.get(transaction)!;
    const fact = derive(transaction);
    known.set(transaction, fact);
    return fact;
  };
};

/** `next` is `prior` admitted again in exactly the same bytes: every fact
 * derived from `prior`'s bytes is `next`'s. */
export const carryAdmittedFacts = (prior: object, next: object): void => {
  for (const known of facts)
    if (known.has(prior)) known.set(next, known.get(prior));
};

/** The out-refs `transaction` spends and reads, by its body: every one,
 * whether or not the transaction resolves it. */
export const outRefsOf = admittedFact(
  (transaction: FraudProofRawL1Transaction) => {
    const body = CML.TransactionBody.from_cbor_hex(transaction.bodyCbor);
    try {
      return Object.freeze({
        spends: inputOutRefs(body.inputs()),
        reads: inputOutRefs(body.reference_inputs()),
      });
    } finally {
      body.free();
    }
  },
);

/**
 * Every unit `transaction` spends, creates or mints, with what its resolved
 * inputs and mint hold of it beyond what it pays out. The ledger balances
 * each unit, so a balance other than zero is what an input left unresolved
 * holds.
 */
export const unitBalancesOf = admittedFact(
  (transaction: FraudProofRawL1Transaction): ReadonlyMap<string, bigint> => {
    const found = new Map<string, bigint>();
    for (const input of transaction.resolvedInputs) {
      addUnitsHeld(
        CML.TransactionOutput.from_cbor_hex(input.outputCbor),
        found,
        1n,
      );
    }
    const body = CML.TransactionBody.from_cbor_hex(transaction.bodyCbor);
    try {
      const outputs = body.outputs();
      try {
        for (let index = 0; index < outputs.len(); index += 1) {
          addUnitsHeld(outputs.get(index), found, -1n);
        }
      } finally {
        outputs.free();
      }
      const mint = body.mint();
      if (mint !== undefined) {
        try {
          addUnits(mint, found, 1n);
        } finally {
          mint.free();
        }
      }
    } finally {
      body.free();
    }
    return found;
  },
);
