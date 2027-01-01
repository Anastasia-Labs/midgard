import { readFileSync } from "node:fs";

const repositoryRoot = new URL("../../../../", import.meta.url);
const BLUEPRINT_SCHEMA_PATH = "onchain/plutarch/blueprint-schema.json";

export const readRepositoryFile = (relativePath: string): string =>
  readFileSync(new URL(relativePath, repositoryRoot), "utf8");

type BlueprintVariant = Readonly<{
  title: string;
  index: number;
  fields?: readonly { readonly title?: string }[];
}>;

const blueprintDefinitions = (
  JSON.parse(readRepositoryFile(BLUEPRINT_SCHEMA_PATH)) as {
    readonly definitions: Readonly<
      Record<string, Readonly<{ anyOf?: readonly BlueprintVariant[] }>>
    >;
  }
).definitions;

export const blueprintVariants = (
  definition: string,
): readonly BlueprintVariant[] => {
  const variants = blueprintDefinitions[definition]?.anyOf;
  if (variants === undefined || variants.length === 0) {
    throw new Error(`Missing blueprint definition ${definition}`);
  }
  return [...variants].sort((a, b) => a.index - b.index);
};

export const blueprintConstructorOrder = (
  definition: string,
): readonly string[] =>
  blueprintVariants(definition).map((variant) => variant.title);
