import { defineDeploymentFamily } from "../members.types.js";

/** The CEK core's semantics steps over staged operands: the byte-string and
 * string builtins (index 7), the linear integer builtins (index 8), and the
 * staged steps placed directly after them, in manifest order. */
export const validationTraceCekCoreStagedMembers = defineDeploymentFamily(
  "validationTraceDispute",
  {
    validationTraceDisputeCekCoreStagedBytes: {
      purpose: "spend",
      reference: {
        role: "V1 validation-trace CEK core staged bytes",
        token: "V1VtCekCoreStaByt",
      },
      validatorTitle:
        "fraud_proofs/validation_trace/cek_core_staged_bytes.main.spend",
      familyPaths: [["cekCoreStages", "stagedBytes"]],
    },
    validationTraceDisputeCekCoreStagedInteger: {
      purpose: "spend",
      reference: {
        role: "V1 validation-trace CEK core staged integer",
        token: "V1VtCekCoreStaInt",
      },
      validatorTitle:
        "fraud_proofs/validation_trace/cek_core_staged_integer.main.spend",
      familyPaths: [["cekCoreStages", "stagedInteger"]],
    },
    /** multiplyInteger and the division builtins over staged operands (index 9). */
    validationTraceDisputeCekCoreStagedProduct: {
      purpose: "spend",
      reference: {
        role: "V1 validation-trace CEK core staged product",
        token: "V1VtCekCoreStaPro",
      },
      validatorTitle:
        "fraud_proofs/validation_trace/cek_core_staged_product.main.spend",
      familyPaths: [["cekCoreStages", "stagedProduct"]],
    },
    /** The serialise loop, which proves serialiseData over its staged result
     * (semantic budget index 10). */
    validationTraceDisputeCekCoreSemanticSerialiseLoop: {
      purpose: "spend",
      reference: {
        role: "V1 validation-trace CEK core semantic serialise loop",
        token: "V1VtCekCoreSemSerLoo",
      },
      validatorTitle:
        "fraud_proofs/validation_trace/cek_core_semantic_serialise_loop.main.spend",
      familyPaths: [["cekCoreStages", "semanticSerialiseLoop"]],
    },
    /** The failure hop of the byte-string, string and integer builtins, which
     * group 7's roots route those builtins to. */
    validationTraceDisputeCekCoreStagedFailure: {
      purpose: "spend",
      reference: {
        role: "V1 validation-trace CEK core staged failure",
        token: "V1VtCekCoreStaFai",
      },
      validatorTitle:
        "fraud_proofs/validation_trace/cek_core_staged_failure.main.spend",
      familyPaths: [["cekCoreStages", "stagedFailure"]],
    },
    /** byteStringToInteger, integerToByteString, shiftByteString and
     * rotateByteString over a staged input (index 11). */
    validationTraceDisputeCekCoreStagedConversion: {
      purpose: "spend",
      reference: {
        role: "V1 validation-trace CEK core staged conversion",
        token: "V1VtCekCoreStaCon",
      },
      validatorTitle:
        "fraud_proofs/validation_trace/cek_core_staged_conversion.main.spend",
      familyPaths: [["cekCoreStages", "stagedConversion"]],
    },
    /** The writeBits loop, which proves writeBits over a long index list
     * (semantic budget index 12) and its failure on an index outside the input. */
    validationTraceDisputeCekCoreStagedWriteBitsLoop: {
      purpose: "spend",
      reference: {
        role: "V1 validation-trace CEK core staged write bits loop",
        token: "V1VtCekCoreStaWriBitLoo",
      },
      validatorTitle:
        "fraud_proofs/validation_trace/cek_core_staged_write_bits_loop.main.spend",
      familyPaths: [["cekCoreStages", "stagedWriteBitsLoop"]],
    },
    /** PV11 multi-scalar multiplication loop (semantic budget index 13,
     * failure slot 3). */
    validationTraceDisputeCekCoreStagedMsmLoop: {
      purpose: "spend",
      reference: {
        role: "V1 validation-trace CEK core staged msm loop",
        token: "V1VtCekCoreStaMsmLoo",
      },
      validatorTitle:
        "fraud_proofs/validation_trace/cek_core_staged_msm_loop.main.spend",
      familyPaths: [["cekCoreStages", "stagedMsmLoop"]],
    },
    /** PV11 dropList / indexArray loop (semantic budget index 14, failure
     * slot 4). */
    validationTraceDisputeCekCoreStagedPv11SeqLoop: {
      purpose: "spend",
      reference: {
        role: "V1 validation-trace CEK core staged pv11 seq loop",
        token: "V1VtCekCoreStaSeqLoo",
      },
      validatorTitle:
        "fraud_proofs/validation_trace/cek_core_staged_pv11_seq_loop.main.spend",
      familyPaths: [["cekCoreStages", "stagedPv11SeqLoop"]],
    },
    /** PV11 insertCoin / lookupCoin / scaleValue loop (semantic budget
     * index 15, failure slot 5). */
    validationTraceDisputeCekCoreStagedPv11ValueCoinLoop: {
      purpose: "spend",
      reference: {
        role: "V1 validation-trace CEK core staged pv11 value coin loop",
        token: "V1VtCekCoreStaValCoi",
      },
      validatorTitle:
        "fraud_proofs/validation_trace/cek_core_staged_pv11_value_coin_loop.main.spend",
      familyPaths: [["cekCoreStages", "stagedPv11ValueCoinLoop"]],
    },
    /** PV11 unionValue / valueContains / unValueData loop (semantic budget
     * index 17, failure slot 6). */
    validationTraceDisputeCekCoreStagedPv11ValueMapLoop: {
      purpose: "spend",
      reference: {
        role: "V1 validation-trace CEK core staged pv11 value map loop",
        token: "V1VtCekCoreStaValMap",
      },
      validatorTitle:
        "fraud_proofs/validation_trace/cek_core_staged_pv11_value_map_loop.main.spend",
      familyPaths: [["cekCoreStages", "stagedPv11ValueMapLoop"]],
    },
    /** PV11 expModInteger / GCD loop (semantic budget index 16, failure
     * slot 7). */
    validationTraceDisputeCekCoreStagedExpModGcd: {
      purpose: "spend",
      reference: {
        role: "V1 validation-trace CEK core staged exp mod gcd",
        token: "V1VtCekCoreStaExpGcd",
      },
      validatorTitle:
        "fraud_proofs/validation_trace/cek_core_staged_expmod_gcd.main.spend",
      familyPaths: [["cekCoreStages", "stagedExpModGcd"]],
    },
    /** Recursive multi-hop ExMemory fold loop (semantic budget index 18,
     * core group 15). */
    validationTraceDisputeCekCoreSemanticMemoryLoop: {
      purpose: "spend",
      reference: {
        role: "V1 validation-trace CEK core semantic memory loop",
        token: "V1VtCekCoreSemMemLoo",
      },
      validatorTitle:
        "fraud_proofs/validation_trace/cek_core_semantic_memory_loop.main.spend",
      familyPaths: [["cekCoreStages", "semanticMemoryLoop"]],
    },
    /** Resumable multi-hop BLS12-381 finalVerify loop for expressions exceeding
     * the 20-leaf direct cap (core group 16). */
    validationTraceDisputeCekCoreStagedBlsFinalLoop: {
      purpose: "spend",
      reference: {
        role: "V1 validation-trace CEK core staged bls final loop",
        token: "V1VtCekCoreStaBlsFin",
      },
      validatorTitle:
        "fraud_proofs/validation_trace/cek_core_staged_bls_final_loop.main.spend",
      familyPaths: [["cekCoreStages", "stagedBlsFinalLoop"]],
    },
  },
);
