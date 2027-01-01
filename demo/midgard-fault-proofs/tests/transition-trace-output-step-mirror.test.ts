import { describe, expect, it } from "vitest";

import { transitionOutputIsWhole } from "../src/transition-trace/output-phases.js";

type WholeStepVector = {
  readonly name: string;
  readonly item: string;
  readonly whole: boolean;
};

// Parity vectors for `output_step_is_whole` (replays vs stages).
const WHOLE_STEP_VECTORS: readonly WholeStepVector[] = [
  {
    name: "replays an enterprise output with a one-byte coin",
    item: "a200581d60aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa018200a0",
    whole: true,
  },
  {
    name: "replays an enterprise output with a nine-byte coin",
    item: "a200581d60aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa01821bffffffffffffffffa0",
    whole: true,
  },
  {
    name: "replays a base output with a one-byte coin",
    item: "a200583900abababababababababababababababababababababababababababababababababababababababababababababababababababababababab018217a0",
    whole: true,
  },
  {
    name: "replays a base output with a five-byte coin",
    item: "a200583900abababababababababababababababababababababababababababababababababababababababababababababababababababababababab01821affffffffa0",
    whole: true,
  },
  {
    name: "replays a base output with a nine-byte coin at the bound",
    item: "a200583900abababababababababababababababababababababababababababababababababababababababababababababababababababababababab01821bffffffffffffffffa0",
    whole: true,
  },
  {
    name: "replays a base output on network seven",
    item: "a200583907abababababababababababababababababababababababababababababababababababababababababababababababababababababababab01821bffffffffffffffffa0",
    whole: true,
  },
  {
    name: "stages a protected-key enterprise output",
    item: "a200581d68aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa01821bffffffffffffffffa0",
    whole: false,
  },
  {
    name: "stages a protected-script enterprise output",
    item: "a200581d78aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa018200a0",
    whole: false,
  },
  {
    name: "stages a protected-key base output",
    item: "a200583908abababababababababababababababababababababababababababababababababababababababababababababababababababababababab018217a0",
    whole: false,
  },
  {
    name: "stages a protected-script base output at the bound",
    item: "a200583938abababababababababababababababababababababababababababababababababababababababababababababababababababababababab01821bffffffffffffffffa0",
    whole: false,
  },
  {
    name: "stages a protected base output on network seven",
    item: "a20058390fabababababababababababababababababababababababababababababababababababababababababababababababababababababababab01821bffffffffffffffffa0",
    whole: false,
  },
  {
    name: "stages an output with one asset",
    item: "a200581d60aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa018200a1581c44444444444444444444444444444444444444444444444444444444a14001",
    whole: false,
  },
  {
    name: "stages an output with one asset ending in an empty map byte",
    item: "a200581d60aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa018200a1581c44444444444444444444444444444444444444444444444444444444a14018a0",
    whole: false,
  },
  {
    name: "stages an output with one asset at the bound",
    item: "a200581d60aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa01821818a1581c44444444444444444444444444444444444444444444444444444444a1410118a0",
    whole: false,
  },
  {
    name: "stages an output with one asset past the bound",
    item: "a200581d60aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa01821a001e8480a1581c44444444444444444444444444444444444444444444444444444444a14001",
    whole: false,
  },
  {
    name: "stages an output with a small inline datum",
    item: "a300581d60aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa018200a0024100",
    whole: false,
  },
  {
    name: "stages an output with a reference script",
    item: "a300581d60aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa018200a003820340",
    whole: false,
  },
  {
    name: "stages an output with a node-heavy inline datum",
    item: "a300581d60aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa01821a004c4b40a00258519f40404040404040404040404040404040404040404040404040404040404040404040404040404040404040404040404040404040404040404040404040404040404040404040404040404040404040ff",
    whole: false,
  },
];

describe("accepted-transaction output step", () => {
  it("decides every parity vector as `output_step_is_whole` does", () => {
    expect(WHOLE_STEP_VECTORS.filter(({ whole }) => whole).length).toBe(6);
    expect(WHOLE_STEP_VECTORS.filter(({ whole }) => !whole).length).toBe(12);
    for (const { name, item, whole } of WHOLE_STEP_VECTORS)
      expect({ name, item, whole: transitionOutputIsWhole(item) }).toEqual({
        name,
        item,
        whole,
      });
  });

  // A whole enterprise output, then the same bytes with an odd digit, a
  // non-hex digit, or nothing: the yield reads bytes, so the mirror refuses
  // any text that is not whole bytes rather than deciding a truncation.
  it("refuses text that is not whole hex bytes", () => {
    const item = `a200581d60${"aa".repeat(28)}018200a0`;
    expect(transitionOutputIsWhole(item)).toBe(true);
    for (const text of [`${item}0`, `${item.slice(0, -2)}g0`, ""])
      expect(() => transitionOutputIsWhole(text)).toThrow(
        "Transition output is not hex",
      );
  });
});
