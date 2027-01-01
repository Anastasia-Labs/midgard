import {
  type Data,
  DataB,
  DataConstr,
  DataI,
  DataList,
  DataMap,
} from "../../src/uplc-data.js";

/** The seeded loops take seconds; the default 5 s is too tight on CI. */
export const SEEDED_TIMEOUT_MS = 120_000;

export const hex = (bytes: Uint8Array): string =>
  Buffer.from(bytes).toString("hex");

/** The rendering the pinned plutus-core outcomes use. */
export const render = (value: Data): string => {
  if (value instanceof DataI) return `I ${value.int.toString()}`;
  if (value instanceof DataB) return `B ${hex(value.bytes)}`;
  if (value instanceof DataList)
    return `L[${value.list.map(render).join(",")}]`;
  if (value instanceof DataMap) {
    return `M[${value.map
      .map(
        (entry) => `${render(entry.fst as Data)}=${render(entry.snd as Data)}`,
      )
      .join(",")}]`;
  }
  if (value instanceof DataConstr) {
    return `C ${value.constr.toString()}[${value.fields.map(render).join(",")}]`;
  }
  throw new Error("unknown Data value");
};
