import type { Data } from "@lucid-evolution/lucid";

export const indexedConstructorObject = <
  T extends ReturnType<typeof Data.Object>,
>(
  index: number,
  schema: T,
): T =>
  ({
    ...schema,
    anyOf: [
      { ...(schema.anyOf as readonly Record<string, unknown>[])[0], index },
    ],
  }) as unknown as T;
