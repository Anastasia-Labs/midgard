import { compareOutRefs, findOutRefIndex } from "@al-ft/midgard-core/out-ref";
import {
  type CML,
  coreToOutRef,
  coreToTxOutput,
  type TxOutput,
  type UTxO,
  withCMLScope,
} from "@lucid-evolution/lucid";

/**
 * A Walk has one explicit output, followed by any wallet change. The ledger
 * indexes references in out-ref order, independent of readFrom insertion order.
 * Leave duplicate references to Lucid's delayed context.
 */
export const planWalkLayout = (
  references: readonly UTxO[],
  staging: readonly UTxO[],
) => {
  const ordered = [...references].sort(compareOutRefs);
  if (
    ordered.some(
      (ref, i) => i > 0 && compareOutRefs(ordered[i - 1]!, ref) === 0,
    )
  )
    return undefined;
  return {
    runOutput: 0n,
    staging: staging.map((ref) => BigInt(findOutRefIndex(ordered, ref)!)),
    matches: (tx: CML.Transaction, isRun: (output: TxOutput) => boolean) =>
      withCMLScope((own) => {
        const body = own(tx.body());
        const refs = own(body.reference_inputs());
        if (refs?.len() !== ordered.length) return false;
        const actual = Array.from({ length: refs.len() }, (_, i) =>
          coreToOutRef(own(refs.get(i))),
        ).sort(compareOutRefs);
        if (actual.some((ref, i) => compareOutRefs(ordered[i]!, ref) !== 0))
          return false;
        const outputs = own(body.outputs());
        for (let i = 0; i < outputs.len(); i++) {
          if (isRun(coreToTxOutput(own(outputs.get(i)))) !== (i === 0))
            return false;
        }
        return outputs.len() > 0;
      }),
  };
};
