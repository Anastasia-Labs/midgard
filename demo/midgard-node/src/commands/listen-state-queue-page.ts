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

/** The linked queue's order is stable only within one authenticated follower view. */
export const stateQueueHeaderPage = (
  headers: readonly string[],
  page: ReadPage,
  viewDigest: Buffer,
) => {
  let offset = 0;
  if (page.cursor !== undefined) {
    if (page.cursor.length !== 60) return { kind: "invalid" } as const;
    if (!page.cursor.subarray(0, 32).equals(viewDigest))
      return { kind: "stale" } as const;
    const index = headers.indexOf(page.cursor.subarray(32).toString("hex"));
    if (index === -1) return { kind: "stale" } as const;
    offset = index + 1;
  }
  const entries = headers.slice(offset, offset + page.limit);
  const nextCursor =
    offset + entries.length < headers.length
      ? Buffer.concat([
          viewDigest,
          Buffer.from(entries.at(-1)!, "hex"),
        ]).toString("hex")
      : null;
  return { kind: "page", entries, nextCursor } as const;
};
