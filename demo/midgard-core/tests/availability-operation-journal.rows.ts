import { DatabaseSync } from "node:sqlite";

export const rows = (database: string, sql: string) => {
  const db = new DatabaseSync(database);
  try {
    return db
      .prepare(sql)
      .all()
      .map((row) => ({ ...row }));
  } finally {
    db.close();
  }
};
