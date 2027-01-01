import { createHash } from "node:crypto";

import { describe, expect, it } from "vitest";

import { UPLCConst } from "../src/uplc-constant.js";
import { DataB, DataI, DataList, DataMap, DataPair } from "../src/uplc-data.js";
import { ErrorUPLC, type UPLCTerm } from "../src/uplc-term.js";
import { forced } from "./cek-executor.semantic-presentation.shapes.js";
import {
  everyStepVerifies,
  pattern,
  run,
} from "./helpers/cek-staged-route-terms.js";
import { app, data, ifThenElse } from "./helpers/cek-uplc-terms.js";
import { builtin } from "./helpers/uplc-builtins.js";

/**
 * A script holding a constant past the direct payload bound and consuming it:
 * the proof-mode run (every step checked by the consensus verifier) reaches
 * the PV11 evaluator's verdict and budget, for Data consumers and for the
 * byte-string, string and integer builtins over the constant.
 */

const LONG = 12_000;

/** 1,200 integers of nine CBOR bytes each: a list past the bound whose every
 * leaf is within it. */
const WIDE_LIST = Array.from(
  { length: 1_200 },
  (_, index) => new DataI(1_000_000_000_000n + BigInt(index)),
);

/** An integer of `LONG` magnitude bytes. */
const LONG_INTEGER = 2n ** BigInt(8 * LONG - 1) + 5n;

/** `LONG / 3` three-byte characters. */
const LONG_TEXT = "€".repeat(LONG / 3);

/** Unit when `condition` holds, else a failure. */
const check = (condition: UPLCTerm): UPLCTerm =>
  ifThenElse(condition, UPLCConst.unit, new ErrorUPLC());

const RUNS: readonly (readonly [
  string,
  UPLCTerm,
  "accepted" | "script_invalid",
])[] = [
  [
    "equalsData of a 12,000-byte Data bytes leaf and itself",
    check(
      app(
        builtin("equalsData"),
        data(new DataB(pattern(LONG))),
        data(new DataB(pattern(LONG))),
      ),
    ),
    "accepted",
  ],
  [
    "equalsData of a 12,000-byte Data bytes leaf and another",
    check(
      app(
        builtin("equalsData"),
        data(new DataB(pattern(LONG))),
        data(new DataB(pattern(LONG, 1))),
      ),
    ),
    "script_invalid",
  ],
  [
    "equalsData of a Data list of 1,200 integers and itself",
    check(
      app(
        builtin("equalsData"),
        data(new DataList(WIDE_LIST)),
        data(new DataList(WIDE_LIST)),
      ),
    ),
    "accepted",
  ],
  [
    "headList of unListData of a Data list of 1,200 integers",
    check(
      app(
        builtin("equalsData"),
        app(
          forced(builtin("headList"), 1),
          app(builtin("unListData"), data(new DataList(WIDE_LIST))),
        ),
        data(WIDE_LIST[0]!),
      ),
    ),
    "accepted",
  ],
  [
    "the key of unMapData of a Data map with a 10,000-byte key",
    check(
      app(
        builtin("equalsData"),
        app(
          forced(builtin("fstPair"), 2),
          app(
            forced(builtin("headList"), 1),
            app(
              builtin("unMapData"),
              data(
                new DataMap([
                  new DataPair(new DataB(pattern(10_000)), new DataI(1n)),
                ]),
              ),
            ),
          ),
        ),
        data(new DataB(pattern(10_000))),
      ),
    ),
    "accepted",
  ],
  [
    "lengthOfByteString of a 12,000-byte string",
    check(
      app(
        builtin("equalsInteger"),
        app(builtin("lengthOfByteString"), UPLCConst.byteString(pattern(LONG))),
        UPLCConst.int(BigInt(LONG)),
      ),
    ),
    "accepted",
  ],
  [
    "sha2_256 of a 12,000-byte string",
    check(
      app(
        builtin("equalsByteString"),
        app(builtin("sha2_256"), UPLCConst.byteString(pattern(LONG))),
        UPLCConst.byteString(
          createHash("sha256").update(pattern(LONG)).digest(),
        ),
      ),
    ),
    "accepted",
  ],
  [
    "encodeUtf8 of a 12,000-byte multibyte string",
    check(
      app(
        builtin("equalsInteger"),
        app(
          builtin("lengthOfByteString"),
          app(builtin("encodeUtf8"), UPLCConst.str(LONG_TEXT)),
        ),
        UPLCConst.int(BigInt(LONG)),
      ),
    ),
    "accepted",
  ],
  [
    "addInteger onto an integer of 12,000 magnitude bytes",
    check(
      app(
        builtin("equalsInteger"),
        app(
          builtin("addInteger"),
          UPLCConst.int(LONG_INTEGER),
          UPLCConst.int(1n),
        ),
        UPLCConst.int(LONG_INTEGER + 1n),
      ),
    ),
    "accepted",
  ],
];

describe("a constant past the direct payload bound consumed in a run", () => {
  it.each(RUNS)(
    "proves %s with the PV11 evaluator's verdict and budget",
    (_, body, kind) => {
      const verdict = run(body, "verdict");
      const proof = run(body, "proof");
      expect(verdict.result.kind).toBe(kind);
      // A failure's detail names the evaluator; its kind is the verdict.
      if (kind === "accepted") expect(proof.result).toEqual(verdict.result);
      else expect(proof.result.kind).toBe(kind);
      expect(proof.execution?.steps.length ?? 0).toBeGreaterThan(0);
      expect(everyStepVerifies(proof)).toBe(true);
    },
  );
});
