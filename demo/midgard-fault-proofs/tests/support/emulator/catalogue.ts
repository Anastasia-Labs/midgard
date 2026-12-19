import { Store, Trie } from "@aiken-lang/merkle-patricia-forestry";
import { compareOutRefs, findOutRefIndex } from "@al-ft/midgard-core";
import { deploymentFraudProofCatalogueCategories } from "@al-ft/midgard-core/deployment-profile";
import { asLucidSchema } from "@al-ft/midgard-core/lucid-data";
import {
  EMPTY_MERKLE_TREE_ROOT,
  FRAUD_PROOF_CATALOGUE_CATEGORY_IDS,
  FRAUD_PROOF_CATALOGUE_ID_BYTE_COUNT,
  type FraudProofCatalogueCategoryDeploymentInfo,
  type FraudProofCatalogueDeploymentInfo,
  type FraudProofs,
  ScriptHashSchema,
} from "@al-ft/midgard-sdk/core";
import { Data, type UTxO } from "@lucid-evolution/lucid";

import { encodePhasMembershipProofRedeemer } from "../../../src/runtime.resolve-fraudulent-header-hash.js";

export const categoryIdSchema = Data.Bytes({
  minLength: FRAUD_PROOF_CATALOGUE_ID_BYTE_COUNT,
  maxLength: FRAUD_PROOF_CATALOGUE_ID_BYTE_COUNT,
});

export const categoryId = (index: number): string => {
  const buf = Buffer.alloc(FRAUD_PROOF_CATALOGUE_ID_BYTE_COUNT);
  buf.writeUInt32BE(index);
  return buf.toString("hex");
};

export const encodeCatalogueKey = (id: string): Buffer =>
  Buffer.from(Data.to(id, asLucidSchema(categoryIdSchema)), "hex");

export const encodeCatalogueValue = (scriptHash: string): Buffer =>
  Buffer.from(Data.to(scriptHash, asLucidSchema(ScriptHashSchema)), "hex");

export const encodeCatalogueMembershipRedeemer = ({
  root,
  categoryId: id,
  categoryScriptHash,
  membershipProofCbor,
}: {
  readonly root: string;
  readonly categoryId: string;
  readonly categoryScriptHash: string;
  readonly membershipProofCbor: string;
}): string =>
  encodePhasMembershipProofRedeemer({
    root,
    keyCbor: Data.to(id, asLucidSchema(categoryIdSchema)),
    valueCbor: Data.to(categoryScriptHash, asLucidSchema(ScriptHashSchema)),
    membershipProofCbor,
  });

export const trieRootHex = (trie: Trie): string =>
  trie.hash == null
    ? EMPTY_MERKLE_TREE_ROOT
    : Buffer.from(trie.hash).toString("hex");

export const ledgerOrderedIndex = (
  candidates: readonly UTxO[],
  target: UTxO,
  label: string,
): bigint => {
  const index = findOutRefIndex([...candidates].sort(compareOutRefs), target);
  if (index === undefined) {
    throw new Error(`Missing ${label} in candidate set`);
  }
  return BigInt(index);
};

/**
 * The fixture's catalogue type. Every category is typed present so family
 * suites read their own entry directly; under a profile that excludes
 * categories (the live testing profiles leave out `validationTraceDispute`)
 * an excluded entry is absent.
 */
export type CatalogueFixtureDeploymentInfo =
  FraudProofCatalogueDeploymentInfo & {
    readonly categories: Readonly<
      Record<
        keyof FraudProofCatalogueDeploymentInfo["categories"],
        FraudProofCatalogueCategoryDeploymentInfo
      >
    >;
  };

/**
 * The deployment's catalogue under the selected profile: an excluded category
 * is absent, as the atomic init leaves it out.
 */
export const buildCatalogueDeploymentInfo = async (
  fraudProofs: FraudProofs,
): Promise<CatalogueFixtureDeploymentInfo> => {
  const catalogueCategories = deploymentFraudProofCatalogueCategories();
  const categories = Object.fromEntries(
    catalogueCategories.map((name) => [
      name,
      {
        categoryId: FRAUD_PROOF_CATALOGUE_CATEGORY_IDS[name],
        scriptHash: fraudProofs[name].spendingScriptHash,
        membershipProofCbor: "",
      },
    ]),
  ) as FraudProofCatalogueDeploymentInfo["categories"];

  const store = new Store(undefined);
  await store.ready();
  const trie = new Trie(store);
  for (const name of catalogueCategories) {
    const category = categories[name]!;
    await trie.insert(
      encodeCatalogueKey(category.categoryId),
      encodeCatalogueValue(category.scriptHash),
    );
  }
  const categoriesWithProofs = { ...categories };
  for (const name of catalogueCategories) {
    const category = categories[name]!;
    const proof = await trie.prove(encodeCatalogueKey(category.categoryId));
    categoriesWithProofs[name] = {
      ...category,
      membershipProofCbor: proof.toCBOR().toString("hex"),
    };
  }
  return {
    root: trieRootHex(trie),
    categories:
      categoriesWithProofs as CatalogueFixtureDeploymentInfo["categories"],
  };
};
