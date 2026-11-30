use midgard/computation_thread as ct
use midgard/fraud_proofs/common.{NativeTxInclusionCarriage}

pub type Datum =
  ct.StepDatum<Data>

pub type Args {
  BindAccepted { carriage: NativeTxInclusionCarriage }
  RecordForced { input_index: Int, output_index: Int }
}

pub type SpendRedeemer =
  ct.StepRedeemer<Args>
