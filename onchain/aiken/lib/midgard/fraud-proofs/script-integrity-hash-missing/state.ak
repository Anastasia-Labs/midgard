use midgard/fraud_proofs/proof_thread_substrate_v1.{VerdictSubjectV1}

pub type BindStateV1 {
  BoundAccepted { subject: VerdictSubjectV1, witness_set_hash: ByteArray }
  PendingForced
}

pub type DecisionStateV1 {
  subject: VerdictSubjectV1,
  script_integrity_hash: ByteArray,
  contains_non_native_script: Bool,
  has_redeemers: Bool,
}

pub type SubjectStateV1 {
  subject: VerdictSubjectV1,
  witness_set_hash: ByteArray,
}

pub const staged_batch_limit: Int = 32

pub const direct_field_item_limit: Int = 64

pub type StagedPhaseV1 {
  ScriptGrammar { checkpoint_hash: ByteArray }
  ScriptScan { checkpoint_hash: ByteArray, contains_non_native_script: Bool }
  ScriptComplete { contains_non_native_script: Bool }
  RedeemerGrammar {
    checkpoint_hash: ByteArray,
    contains_non_native_script: Bool,
  }
}

pub type StagedStateV1 {
  subject: VerdictSubjectV1,
  witness_set_hash: ByteArray,
  script_integrity_hash: ByteArray,
  phase: StagedPhaseV1,
}
