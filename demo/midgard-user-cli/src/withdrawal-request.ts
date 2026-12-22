/**
 * What an L2 key holder needs to ask for a withdrawal, with no L1 access and no
 * file: the checks on the L2 output, read from a node, and the withdrawal body
 * the owner signs. It loads in a browser, so the key that signs never has to
 * leave the page that holds it.
 */
import { decodeMidgardAddressText } from "@al-ft/midgard-core/codec";
import { replacePlutusConstrFieldCbor } from "@al-ft/midgard-core/plutus-data-cbor";
import * as SDK from "@al-ft/midgard-sdk/core";
import * as SDKUsers from "@al-ft/midgard-sdk/users";
import { type Assets, Data, type OutRef } from "@lucid-evolution/lucid";

import { type UserNode } from "./node.js";
import { cardanoDatumCbor, parseAddressData, refuse } from "./options.js";

export { connectMidgardNode, type UserNode } from "./node.js";

export const nonAdaPolicyIds = (assets: Assets): string[] => {
  const policies = new Set<string>();
  for (const [unit, amount] of Object.entries(assets)) {
    if (unit === "lovelace" || amount <= 0n) continue;
    policies.add(unit.slice(0, 56).toLowerCase());
  }
  return [...policies];
};

export const resolveBridgedPolicyMap = async (
  l2PolicyIds: readonly string[],
  node: UserNode,
  extraPolicies: ReadonlyMap<string, string>,
): Promise<ReadonlyMap<string, string>> => {
  const missing = l2PolicyIds.filter(
    (policyId) => !extraPolicies.has(policyId),
  );
  if (missing.length === 0 || node.bridgedPolicies === undefined) {
    return extraPolicies;
  }
  // MidgardNodeProvider.getBridgedPolicies already verifies every
  // (l2PolicyId, l1PolicyId) preimage at the HTTP trust boundary.
  const resolved = new Map(extraPolicies);
  const remote = await node.bridgedPolicies(missing);
  for (const [l2PolicyId, l1PolicyId] of Object.entries(remote)) {
    resolved.set(l2PolicyId.toLowerCase(), l1PolicyId.toLowerCase());
  }
  return resolved;
};

export const mapWithdrawableAssetsToL1 = (
  l2Assets: Assets,
  bridgedPolicies: ReadonlyMap<string, string>,
):
  | { readonly ok: true; readonly l1Assets: Assets }
  | { readonly ok: false; readonly unbridgedPolicies: readonly string[] } => {
  const l1Assets: Record<string, bigint> = {};
  const unbridged = new Set<string>();
  for (const [unit, amount] of Object.entries(l2Assets)) {
    if (amount <= 0n) continue;
    if (unit === "lovelace") {
      l1Assets.lovelace = amount;
      continue;
    }
    const l2PolicyId = unit.slice(0, 56).toLowerCase();
    const assetName = unit.slice(56).toLowerCase();
    const l1PolicyId = bridgedPolicies.get(l2PolicyId);
    if (l1PolicyId === undefined) {
      unbridged.add(l2PolicyId);
      continue;
    }
    l1Assets[`${l1PolicyId}${assetName}`] = amount;
  }
  if (unbridged.size > 0) {
    return { ok: false, unbridgedPolicies: [...unbridged].sort() };
  }
  return { ok: true, l1Assets };
};

const errorText = (cause: unknown) =>
  cause instanceof Error ? cause.message : String(cause);

/** The output's owning key hash; a script-owned output cannot be withdrawn
 * by a key signature. */
const selectedOutputOwner = (address: string): string => {
  let credential: ReturnType<
    typeof decodeMidgardAddressText
  >["paymentCredential"];
  try {
    credential = decodeMidgardAddressText(address).paymentCredential;
  } catch (cause) {
    return refuse(`Selected L2 UTxO address is invalid: ${errorText(cause)}`);
  }
  return credential.kind === "PubKey"
    ? credential.hash.toString("hex")
    : refuse("Selected L2 UTxO must be owned by a key credential.");
};

/** A withdrawal is classified against the committed ledger. */
const requireCommittedProducer = (txHash: string, status: string): void => {
  if (status === "committed" || status === "not_found") return;
  refuse(
    `Producing L2 tx ${txHash} is ${status}, not committed; wait for the producing tx to commit before withdrawing its output.`,
  );
};

export const requireMatchingNode = async (
  node: UserNode,
  hubOraclePolicyId: string,
): Promise<void> => {
  const served = await node.hubOraclePolicyId();
  if (served !== hubOraclePolicyId)
    refuse(
      `The node serves hubOraclePolicyId ${served ?? "(none reported)"}, not this manifest's ${hubOraclePolicyId}.`,
    );
};

/** First contact: the node's view of the selected output, checked. */
export const readSelectedOutput = async (
  node: UserNode,
  hubOraclePolicyId: string,
  outRef: OutRef,
  signerKeyHash: string,
  extraL1Policies: ReadonlyMap<string, string>,
): Promise<{ readonly owner: string; readonly valueCbor: string }> => {
  await requireMatchingNode(node, hubOraclePolicyId);
  const selected = await node.utxoByOutRef(outRef);
  if (selected === undefined)
    return refuse(
      `The node has no unspent L2 output ${outRef.txHash}#${outRef.outputIndex.toString()}.`,
    );
  requireCommittedProducer(outRef.txHash, await node.txStatus(outRef.txHash));
  const owner = selectedOutputOwner(selected.address);
  if (owner !== signerKeyHash)
    refuse(
      `Selected L2 UTxO is owned by ${owner}, not withdrawal signer ${signerKeyHash}.`,
    );
  const bridgedMap = await resolveBridgedPolicyMap(
    nonAdaPolicyIds(selected.assets),
    node,
    extraL1Policies,
  );
  const mapped = mapWithdrawableAssetsToL1(selected.assets, bridgedMap);
  if (!mapped.ok) {
    return refuse(
      `Selected L2 UTxO holds unbridged L2-native policy ${mapped.unbridgedPolicies.join(", ")}, which cannot be withdrawn to L1. Transfer withdrawable ADA/bridged assets into a separate UTxO first (or pass --l1-policy <hex> if bridged from L1).`,
    );
  }
  return {
    owner,
    valueCbor: Data.to(SDKUsers.assetsToValue(mapped.l1Assets), SDK.Value),
  };
};

/** The body the output's owner signs: the whole output, to one L1 address. */
export const withdrawalBodyCbor = (request: {
  readonly l2OutRef: OutRef;
  /** The output's owning key hash. */
  readonly owner: string;
  readonly valueCbor: string;
  readonly l1Address: string;
  readonly l1Datum: string | null;
}): string => {
  const placeholder: SDK.WithdrawalBody = {
    l2_outref: {
      transactionId: request.l2OutRef.txHash,
      outputIndex: BigInt(request.l2OutRef.outputIndex),
    },
    l2_owner: request.owner,
    l2_value: new Map(),
    l1_address: parseAddressData(request.l1Address, "--l1-address"),
    l1_datum: "NoDatum",
  };
  return replacePlutusConstrFieldCbor(
    replacePlutusConstrFieldCbor(
      Data.to(placeholder, SDK.WithdrawalBody),
      [2],
      request.valueCbor,
    ),
    [4],
    cardanoDatumCbor(request.l1Datum),
  );
};
