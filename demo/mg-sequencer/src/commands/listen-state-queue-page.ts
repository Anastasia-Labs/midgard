export type ReadPage = {
  readonly limit: number;
  readonly cursor: Buffer | undefined;
};

export const parseReadPage = (
  params: Readonly<Record<string, unknown>>,
  cursorBytes = 32,
): ReadPage => {
  const rawLimit = params.limit ?? "25";
  const rawCursor = params.cursor;
  if (
    typeof rawLimit !== "string" ||
    !/^[1-9][0-9]{0,2}$/u.test(rawLimit) ||
    Number(rawLimit) > 100
  )
    throw new Error("limit must be an integer from 1 to 100");
  if (
    rawCursor !== undefined &&
    (typeof rawCursor !== "string" ||
      rawCursor.length !== cursorBytes * 2 ||
      !/^(?:[0-9a-f]{2}){1,80}$/u.test(rawCursor))
  )
    throw new Error("cursor must be a bounded lowercase hex key");
  return {
    limit: Number(rawLimit),
    cursor:
      rawCursor === undefined
        ? undefined
        : Buffer.from(rawCursor as string, "hex"),
  };
};
