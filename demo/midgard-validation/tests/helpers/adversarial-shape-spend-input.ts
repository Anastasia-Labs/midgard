import { encodeMidgardCekCardanoFlatProgram } from "../../src/cek-program.cardano-flat.js";
import { type ValidationMachineReplayInput } from "../../src/index.js";
import { UPLCConst } from "../../src/uplc-constant.js";
import { UPLCProgram } from "../../src/uplc-term.js";
import { buildCekProgramFromRawFlat } from "../validation-fixtures.flat-program.js";
import { MIDGARD_CEK_ADVERSARIAL_SHAPES } from "./cek-adversarial-shapes.js";
import { app, lam, seq, v } from "./cek-uplc-terms.js";
import {
  MIDGARD_TX_EX_UNITS_CAP,
  plutusV3SpendInput,
} from "./plutus-spend-input.js";

/** The shape's script, returning unit so the spend is accepted. */
export const shapeSpendInput = (
  label: string,
  n: number,
): Promise<ValidationMachineReplayInput> => {
  const shape = MIDGARD_CEK_ADVERSARIAL_SHAPES.find(
    (entry) => entry.label === label,
  );
  if (shape === undefined) throw new Error(`unknown shape ${label}`);
  const script = lam(seq(app(shape.term(n), v(0)), UPLCConst.unit));
  return plutusV3SpendInput(
    buildCekProgramFromRawFlat(
      encodeMidgardCekCardanoFlatProgram(new UPLCProgram([1, 1, 0], script)),
    ),
    MIDGARD_TX_EX_UNITS_CAP,
  );
};
