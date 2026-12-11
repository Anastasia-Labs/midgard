//! Canonical Midgard V1 rejection codes, consensus phases, and structured
//! `RejectSubject` coordinates matching `demo/midgard-validation/src/types.ts`
//! and `demo/midgard-validation/src/reject-subject.ts` 1-to-1.

/// Exact numeric IDs matching `MidgardValidationPhase` in `midgard-core`.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(u8)]
pub enum ConsensusPhase {
    CanonicalDecode = 0,
    CompactBinding = 1,
    StaticLedgerRules = 2,
    InputSets = 3,
    Signatures = 4,
    PhaseANativeScripts = 5,
    PhaseAScriptPreconditions = 6,
    ResolveInputs = 7,
    ScriptSources = 8,
    NativeScripts = 9,
    ScriptIntegrity = 10,
    Cek = 11,
    ValueAndMint = 12,
    #[allow(dead_code)]
    Terminal = 13,
}

/// Stable numeric IDs mapped 1-to-1 with `RejectCodes` in TypeScript.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(u16)]
#[allow(dead_code)]
pub enum RejectCode {
    CborDeserialization = 1,
    TxHashMismatch = 2,
    UnsupportedFieldNonEmpty = 3,
    EmptyInputs = 4,
    DuplicateInputInTx = 5,
    InvalidOutput = 6,
    InvalidFieldType = 7,
    InputNotFound = 8,
    DoubleSpend = 9,
    DependencyCycle = 10,
    DependsOnRejectedTx = 11,
    InvalidValidityIntervalFormat = 12,
    ValidityIntervalMismatch = 13,
    MinFee = 14,
    MinAda = 15,
    ValueNotPreserved = 16,
    MissingRequiredWitness = 17,
    InvalidSignature = 18,
    NativeScriptInvalid = 19,
    PlutusScriptInvalid = 20,
    PlutusEvaluationUnavailable = 21,
    IsValidFalseForbidden = 22,
    AuxDataForbidden = 23,
    CertificatesForbidden = 24,
    NonZeroWithdrawal = 25,
    NetworkIdMismatch = 26,
    TxVersion = 27,
    TxSize = 28,
    ValueSize = 29,
    InputCount = 30,
    ReferenceInputCount = 31,
    OutputCount = 32,
    AddressWitnessCount = 33,
    RequiredSignerCount = 34,
    ScriptExecutionCount = 35,
    ObserverCount = 36,
    FieldPreimageSize = 37,
    LedgerOutputSize = 38,
    DatumSize = 39,
    ScriptProgramSize = 40,
    ScriptProgramEncoding = 41,
    ScriptProgramAggregateSize = 42,
    NativeScriptDepth = 43,
    NativeScriptNodeCount = 44,
    RedeemerSize = 45,
    AssetCount = 46,
    MintForbidden = 47,
    ReferenceInputForbidden = 48,
    ScriptFeatureForbidden = 49,
    TxExUnits = 50,
}

pub const REJECT_SOURCE_KIND_SPEND: u64 = 0;
pub const REJECT_SOURCE_KIND_REFERENCE: u64 = 1;

pub const PURPOSE_KIND_SPEND: u64 = 0;
pub const PURPOSE_KIND_MINT: u64 = 1;
pub const PURPOSE_KIND_OBSERVE: u64 = 2;
pub const PURPOSE_KIND_RECEIVE: u64 = 3;

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum RejectSubject {
    FieldItemWidthIllegal {
        field_index: u64,
        item_index: u64,
    },
    DuplicateInput {
        first_field_index: u64,
        first_item_index: u64,
        second_field_index: u64,
        second_item_index: u64,
    },
    AddressWitnessSignatureInvalid {
        index: u64,
    },
    RequiredSignerUnsigned {
        index: u64,
    },
    WitnessNativeScriptFalse {
        index: u64,
    },
    WitnessNativeScriptMalformed {
        index: u64,
    },
    WitnessScriptHeaderMalformed {
        index: u64,
    },
    ObserverOrderInvalid {
        index: u64,
    },
    ScriptIntegrityHashMissing,
    ObserversForbiddenOnUntaggedNetwork,
    InputNotFound {
        source_kind: u64,
        index: u64,
    },
    InputSpentOutputNonCanonical {
        source_kind: u64,
        index: u64,
    },
    SpendInputSignerMissing {
        index: u64,
    },
    ProtectedOutputSignerMissing {
        index: u64,
    },
    ScriptSourceMissing {
        purpose_kind: u64,
        purpose_index: u64,
    },
    RedeemerMissing {
        purpose_kind: u64,
        purpose_index: u64,
    },
    #[allow(dead_code)]
    RedeemerMalformed {
        index: u64,
    },
    UnusedRedeemer {
        index: u64,
    },
    UnusedScriptWitness {
        index: u64,
    },
    ScriptIntegrityHashMismatch,
    ExecutionNativeScriptFalse {
        purpose_kind: u64,
        purpose_index: u64,
    },
    ReceivePurposePlutusV3Forbidden {
        purpose_kind: u64,
        purpose_index: u64,
    },
    PlutusExecutionFailed {
        purpose_kind: u64,
        purpose_index: u64,
    },
    OutputNonCanonical {
        index: u64,
    },
    OutputBelowMinAda {
        index: u64,
    },
    OutputReferenceScriptMalformed {
        index: u64,
    },
    OutputReferenceScriptNodeLimit {
        index: u64,
    },
    OutputReferenceScriptDepthLimit {
        index: u64,
    },
    InputAssetAccumulationLimit {
        index: u64,
        asset_index: u64,
    },
    OutputAssetAccumulationLimit {
        index: u64,
        asset_index: u64,
    },
    MintAssetAccumulationLimit {
        index: u64,
    },
    PlutusScriptUndecodable {
        item_kind: u64,
        index: u64,
        refusal_class: u64,
    },
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Rejection {
    pub tx_id: [u8; 32],
    pub code: RejectCode,
    pub detail: Option<String>,
    pub consensus_phase: ConsensusPhase,
    pub subject: Option<RejectSubject>,
}

impl Rejection {
    pub fn new(
        tx_id: [u8; 32],
        code: RejectCode,
        detail: Option<String>,
        consensus_phase: ConsensusPhase,
        subject: Option<RejectSubject>,
    ) -> Self {
        Self {
            tx_id,
            code,
            detail,
            consensus_phase,
            subject,
        }
    }

    /// Serializes `(code, phase, subject, detail)` into our compact binary wire format.
    pub fn encode_wire(&self, out: &mut Vec<u8>) {
        out.extend_from_slice(&(self.code as u16).to_le_bytes());
        out.push(self.consensus_phase as u8);
        match &self.subject {
            None => out.push(0),
            Some(subject) => encode_subject_wire(subject, out),
        }
        match &self.detail {
            None => out.extend_from_slice(&0xffffu16.to_le_bytes()),
            Some(detail) => {
                let bytes = detail.as_bytes();
                let len = bytes.len().min(0xfffe) as u16;
                out.extend_from_slice(&len.to_le_bytes());
                out.extend_from_slice(&bytes[..len as usize]);
            }
        }
    }
}

fn encode_subject_wire(subject: &RejectSubject, out: &mut Vec<u8>) {
    match *subject {
        RejectSubject::FieldItemWidthIllegal {
            field_index,
            item_index,
        } => {
            out.push(1);
            out.extend_from_slice(&field_index.to_le_bytes());
            out.extend_from_slice(&item_index.to_le_bytes());
        }
        RejectSubject::DuplicateInput {
            first_field_index,
            first_item_index,
            second_field_index,
            second_item_index,
        } => {
            out.push(2);
            out.extend_from_slice(&first_field_index.to_le_bytes());
            out.extend_from_slice(&first_item_index.to_le_bytes());
            out.extend_from_slice(&second_field_index.to_le_bytes());
            out.extend_from_slice(&second_item_index.to_le_bytes());
        }
        RejectSubject::AddressWitnessSignatureInvalid { index } => {
            out.push(3);
            out.extend_from_slice(&index.to_le_bytes());
        }
        RejectSubject::RequiredSignerUnsigned { index } => {
            out.push(4);
            out.extend_from_slice(&index.to_le_bytes());
        }
        RejectSubject::WitnessNativeScriptFalse { index } => {
            out.push(5);
            out.extend_from_slice(&index.to_le_bytes());
        }
        RejectSubject::WitnessNativeScriptMalformed { index } => {
            out.push(6);
            out.extend_from_slice(&index.to_le_bytes());
        }
        RejectSubject::WitnessScriptHeaderMalformed { index } => {
            out.push(7);
            out.extend_from_slice(&index.to_le_bytes());
        }
        RejectSubject::ObserverOrderInvalid { index } => {
            out.push(8);
            out.extend_from_slice(&index.to_le_bytes());
        }
        RejectSubject::ScriptIntegrityHashMissing => {
            out.push(9);
        }
        RejectSubject::ObserversForbiddenOnUntaggedNetwork => {
            out.push(10);
        }
        RejectSubject::InputNotFound { source_kind, index } => {
            out.push(11);
            out.extend_from_slice(&source_kind.to_le_bytes());
            out.extend_from_slice(&index.to_le_bytes());
        }
        RejectSubject::InputSpentOutputNonCanonical { source_kind, index } => {
            out.push(12);
            out.extend_from_slice(&source_kind.to_le_bytes());
            out.extend_from_slice(&index.to_le_bytes());
        }
        RejectSubject::SpendInputSignerMissing { index } => {
            out.push(13);
            out.extend_from_slice(&index.to_le_bytes());
        }
        RejectSubject::ProtectedOutputSignerMissing { index } => {
            out.push(14);
            out.extend_from_slice(&index.to_le_bytes());
        }
        RejectSubject::ScriptSourceMissing {
            purpose_kind,
            purpose_index,
        } => {
            out.push(15);
            out.extend_from_slice(&purpose_kind.to_le_bytes());
            out.extend_from_slice(&purpose_index.to_le_bytes());
        }
        RejectSubject::RedeemerMissing {
            purpose_kind,
            purpose_index,
        } => {
            out.push(16);
            out.extend_from_slice(&purpose_kind.to_le_bytes());
            out.extend_from_slice(&purpose_index.to_le_bytes());
        }
        RejectSubject::RedeemerMalformed { index } => {
            out.push(17);
            out.extend_from_slice(&index.to_le_bytes());
        }
        RejectSubject::UnusedRedeemer { index } => {
            out.push(18);
            out.extend_from_slice(&index.to_le_bytes());
        }
        RejectSubject::UnusedScriptWitness { index } => {
            out.push(19);
            out.extend_from_slice(&index.to_le_bytes());
        }
        RejectSubject::ScriptIntegrityHashMismatch => {
            out.push(20);
        }
        RejectSubject::ExecutionNativeScriptFalse {
            purpose_kind,
            purpose_index,
        } => {
            out.push(21);
            out.extend_from_slice(&purpose_kind.to_le_bytes());
            out.extend_from_slice(&purpose_index.to_le_bytes());
        }
        RejectSubject::ReceivePurposePlutusV3Forbidden {
            purpose_kind,
            purpose_index,
        } => {
            out.push(22);
            out.extend_from_slice(&purpose_kind.to_le_bytes());
            out.extend_from_slice(&purpose_index.to_le_bytes());
        }
        RejectSubject::PlutusExecutionFailed {
            purpose_kind,
            purpose_index,
        } => {
            out.push(23);
            out.extend_from_slice(&purpose_kind.to_le_bytes());
            out.extend_from_slice(&purpose_index.to_le_bytes());
        }
        RejectSubject::OutputNonCanonical { index } => {
            out.push(24);
            out.extend_from_slice(&index.to_le_bytes());
        }
        RejectSubject::OutputBelowMinAda { index } => {
            out.push(25);
            out.extend_from_slice(&index.to_le_bytes());
        }
        RejectSubject::OutputReferenceScriptMalformed { index } => {
            out.push(26);
            out.extend_from_slice(&index.to_le_bytes());
        }
        RejectSubject::OutputReferenceScriptNodeLimit { index } => {
            out.push(27);
            out.extend_from_slice(&index.to_le_bytes());
        }
        RejectSubject::OutputReferenceScriptDepthLimit { index } => {
            out.push(28);
            out.extend_from_slice(&index.to_le_bytes());
        }
        RejectSubject::InputAssetAccumulationLimit { index, asset_index } => {
            out.push(29);
            out.extend_from_slice(&index.to_le_bytes());
            out.extend_from_slice(&asset_index.to_le_bytes());
        }
        RejectSubject::OutputAssetAccumulationLimit { index, asset_index } => {
            out.push(30);
            out.extend_from_slice(&index.to_le_bytes());
            out.extend_from_slice(&asset_index.to_le_bytes());
        }
        RejectSubject::MintAssetAccumulationLimit { index } => {
            out.push(31);
            out.extend_from_slice(&index.to_le_bytes());
        }
        RejectSubject::PlutusScriptUndecodable {
            item_kind,
            index,
            refusal_class,
        } => {
            out.push(32);
            out.extend_from_slice(&item_kind.to_le_bytes());
            out.extend_from_slice(&index.to_le_bytes());
            out.extend_from_slice(&refusal_class.to_le_bytes());
        }
    }
}
