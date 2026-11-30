import * as SDK from "@al-ft/midgard-sdk/core";
import { Data as LucidData } from "@lucid-evolution/lucid";
import { Effect } from "effect";

import { PendingBlockFinalizationsDB } from "../../database/index.js";
import { DatabaseError } from "../../database/utils/common.js";

export const decodeHeader = (
  record: PendingBlockFinalizationsDB.Record,
): Effect.Effect<SDK.Header, DatabaseError> =>
  Effect.try({
    try: () =>
      LucidData.from(
        record[PendingBlockFinalizationsDB.Columns.HEADER_CBOR].toString("hex"),
        SDK.Header,
      ) as SDK.Header,
    catch: (cause) =>
      new DatabaseError({
        table: PendingBlockFinalizationsDB.tableName,
        message: "Failed to decode pending block header CBOR for DA payload",
        cause,
      }),
  });
