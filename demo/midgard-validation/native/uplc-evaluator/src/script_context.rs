//! Direct canonical PlutusV3 and MidgardV1 `ScriptContext` CBOR encoder,
//! matching `demo/midgard-validation/src/script-context.encode-cbor.ts` bit-for-bit.

use std::sync::Arc;

use crate::cbor::{write_cbor_map_header, write_plutus_data_bytes, write_plutus_data_int};
use crate::tx_v1::{Credential, CredentialKind, DecodedAddress, DecodedOutput, LedgerRedeemer};

const CONSTR0_EMPTY: &[u8] = &[0xd8, 0x79, 0x80];
const CONSTR1_EMPTY: &[u8] = &[0xd8, 0x7a, 0x80];
const CONSTR2_EMPTY: &[u8] = &[0xd8, 0x7b, 0x80];
const CONSTR0_OPEN: &[u8] = &[0xd8, 0x79, 0x9f];
const CONSTR1_OPEN: &[u8] = &[0xd8, 0x7a, 0x9f];
const CONSTR2_OPEN: &[u8] = &[0xd8, 0x7b, 0x9f];
const CONSTR3_OPEN: &[u8] = &[0xd8, 0x7c, 0x9f];
const EMPTY_LIST: u8 = 0x80;
const OPEN_LIST: u8 = 0x9f;
const BREAK: u8 = 0xff;
const EMPTY_MAP: u8 = 0xa0;
const ZERO_INT: u8 = 0x00;
const ADA_VALUE_ENTRY_PREFIX: &[u8] = &[0x40, 0xa1, 0x40];

#[derive(Debug, Clone, Copy)]
pub struct L1SlotConfig {
    pub zero_time: u64,
    pub zero_slot: u64,
    pub slot_length: u64,
}

impl L1SlotConfig {
    #[inline]
    pub fn slot_to_posix_ms(self, slot: u64) -> i128 {
        (self.zero_time as i128)
            + ((slot as i128) - (self.zero_slot as i128)) * (self.slot_length as i128)
    }
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum AddressEncoding {
    Cardano,
    Midgard,
}

#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ScriptPurpose {
    Mint {
        policy_id: [u8; 28],
    },
    Spend {
        script_hash: [u8; 28],
        outref: [u8; 38],
    },
    Observe {
        script_hash: [u8; 28],
    },
    Receive {
        script_hash: [u8; 28],
    },
}

impl ScriptPurpose {
    pub fn script_hash(&self) -> [u8; 28] {
        match *self {
            Self::Mint { policy_id } => policy_id,
            Self::Spend { script_hash, .. } => script_hash,
            Self::Observe { script_hash } => script_hash,
            Self::Receive { script_hash } => script_hash,
        }
    }

    pub fn purpose_kind(&self) -> u64 {
        match self {
            Self::Spend { .. } => crate::reject::PURPOSE_KIND_SPEND,
            Self::Mint { .. } => crate::reject::PURPOSE_KIND_MINT,
            Self::Observe { .. } => crate::reject::PURPOSE_KIND_OBSERVE,
            Self::Receive { .. } => crate::reject::PURPOSE_KIND_RECEIVE,
        }
    }

    pub fn label(&self) -> &'static str {
        match self {
            Self::Spend { .. } => "spend",
            Self::Mint { .. } => "mint",
            Self::Observe { .. } => "observe",
            Self::Receive { .. } => "receive",
        }
    }
}

pub struct ResolvedInputView<'a> {
    pub outref: [u8; 38],
    pub output: &'a DecodedOutput<'a>,
}

pub struct ScriptContextMintPolicy<'a> {
    pub policy_id: [u8; 28],
    pub assets: Vec<(&'a [u8], i128)>,
}

pub struct ScriptContextRedeemerEntry<'a> {
    pub purpose: &'a ScriptPurpose,
    pub redeemer: &'a LedgerRedeemer<'a>,
}

pub struct ScriptContextView<'a> {
    pub tx_id: [u8; 32],
    pub inputs: &'a [ResolvedInputView<'a>],
    pub reference_inputs: &'a [ResolvedInputView<'a>],
    pub outputs: &'a [Arc<DecodedOutput<'a>>],
    pub fee: u64,
    pub validity_interval_start: Option<u64>,
    pub validity_interval_end: Option<u64>,
    pub l1_slot_config: L1SlotConfig,
    /// Already sorted ascending by raw bytes.
    pub observers: &'a [[u8; 28]],
    /// Already sorted ascending and deduplicated by raw bytes.
    pub signatories: &'a [[u8; 28]],
    /// Already sorted ascending by policy_id and asset_name, non-zero quantities.
    pub mint: &'a [ScriptContextMintPolicy<'a>],
    /// Already sorted by `(redeemer.tag, redeemer.index)`.
    pub redeemers: &'a [ScriptContextRedeemerEntry<'a>],
}

#[inline]
fn write_credential(out: &mut Vec<u8>, cred: Credential) {
    out.extend_from_slice(match cred.kind {
        CredentialKind::PubKey => CONSTR0_OPEN,
        CredentialKind::Script => CONSTR1_OPEN,
    });
    write_plutus_data_bytes(out, &cred.hash);
    out.push(BREAK);
}

fn write_address(out: &mut Vec<u8>, addr: DecodedAddress, encoding: AddressEncoding) {
    out.extend_from_slice(if encoding == AddressEncoding::Midgard && addr.protected {
        CONSTR1_OPEN
    } else {
        CONSTR0_OPEN
    });
    write_credential(out, addr.payment);
    match addr.stake {
        None => out.extend_from_slice(CONSTR1_EMPTY),
        Some(stake) => {
            out.extend_from_slice(CONSTR0_OPEN);
            out.extend_from_slice(CONSTR0_OPEN);
            write_credential(out, stake);
            out.push(BREAK);
            out.push(BREAK);
        }
    }
    out.push(BREAK);
}

fn write_output_value(out: &mut Vec<u8>, output: &DecodedOutput<'_>) {
    let coin = output.value.lovelace;
    let has_coin = coin != 0;
    let map_len = (has_coin as usize) + output.value.policies.len();
    if map_len == 0 {
        out.push(EMPTY_MAP);
        return;
    }
    write_cbor_map_header(out, map_len);
    if has_coin {
        out.extend_from_slice(ADA_VALUE_ENTRY_PREFIX);
        write_plutus_data_int(out, coin as i128);
    }
    // Policies and asset names inside `DecodedOutput.value` are already strictly
    // sorted ascending by raw bytes (enforced by `decode_midgard_value_at`).
    for policy in &output.value.policies {
        write_plutus_data_bytes(out, &policy.policy_id);
        write_cbor_map_header(out, policy.assets.len());
        for (name, qty) in &policy.assets {
            write_plutus_data_bytes(out, name);
            write_plutus_data_int(out, *qty as i128);
        }
    }
}

fn write_mint(out: &mut Vec<u8>, mint: &[ScriptContextMintPolicy<'_>]) {
    if mint.is_empty() {
        out.push(EMPTY_MAP);
        return;
    }
    write_cbor_map_header(out, mint.len());
    for policy in mint {
        write_plutus_data_bytes(out, &policy.policy_id);
        write_cbor_map_header(out, policy.assets.len());
        for (name, qty) in &policy.assets {
            write_plutus_data_bytes(out, name);
            write_plutus_data_int(out, *qty);
        }
    }
}

fn write_tx_out(out: &mut Vec<u8>, output: &DecodedOutput<'_>, encoding: AddressEncoding) {
    out.extend_from_slice(CONSTR0_OPEN);
    write_address(out, output.address, encoding);
    write_output_value(out, output);
    match &output.inline_datum_cbor {
        None => out.extend_from_slice(CONSTR0_EMPTY),
        Some(datum_cbor) => {
            out.extend_from_slice(CONSTR2_OPEN);
            out.extend_from_slice(datum_cbor);
            out.push(BREAK);
        }
    }
    match &output.script_ref {
        None => out.extend_from_slice(CONSTR1_EMPTY),
        Some(script_ref) => {
            out.extend_from_slice(CONSTR0_OPEN);
            write_plutus_data_bytes(out, &script_ref.hash);
            out.push(BREAK);
        }
    }
    out.push(BREAK);
}

#[inline]
fn write_tx_out_ref(out: &mut Vec<u8>, outref: &[u8; 38]) {
    let tx_id = &outref[3..35];
    let output_index = u16::from_be_bytes([outref[36], outref[37]]);
    out.extend_from_slice(CONSTR0_OPEN);
    write_plutus_data_bytes(out, tx_id);
    write_plutus_data_int(out, output_index as i128);
    out.push(BREAK);
}

fn write_tx_inputs(out: &mut Vec<u8>, inputs: &[ResolvedInputView<'_>], encoding: AddressEncoding) {
    if inputs.is_empty() {
        out.push(EMPTY_LIST);
        return;
    }
    out.push(OPEN_LIST);
    for input in inputs {
        out.extend_from_slice(CONSTR0_OPEN);
        write_tx_out_ref(out, &input.outref);
        write_tx_out(out, input.output, encoding);
        out.push(BREAK);
    }
    out.push(BREAK);
}

fn write_tx_outputs(
    out: &mut Vec<u8>,
    outputs: &[Arc<DecodedOutput<'_>>],
    encoding: AddressEncoding,
) {
    if outputs.is_empty() {
        out.push(EMPTY_LIST);
        return;
    }
    out.push(OPEN_LIST);
    for output in outputs {
        write_tx_out(out, output, encoding);
    }
    out.push(BREAK);
}

fn write_bound(
    out: &mut Vec<u8>,
    slot_config: L1SlotConfig,
    slot: Option<u64>,
    inf_empty: &[u8],
    finite_inclusive: &[u8],
) {
    match slot {
        None => {
            out.extend_from_slice(CONSTR0_OPEN);
            out.extend_from_slice(inf_empty);
            out.extend_from_slice(CONSTR1_EMPTY);
            out.push(BREAK);
        }
        Some(s) => {
            out.extend_from_slice(CONSTR0_OPEN);
            out.extend_from_slice(CONSTR1_OPEN);
            write_plutus_data_int(out, slot_config.slot_to_posix_ms(s));
            out.push(BREAK);
            out.extend_from_slice(finite_inclusive);
            out.push(BREAK);
        }
    }
}

fn write_valid_range(out: &mut Vec<u8>, view: &ScriptContextView<'_>) {
    out.extend_from_slice(CONSTR0_OPEN);
    write_bound(
        out,
        view.l1_slot_config,
        view.validity_interval_start,
        CONSTR0_EMPTY,
        CONSTR1_EMPTY,
    );
    write_bound(
        out,
        view.l1_slot_config,
        view.validity_interval_end,
        CONSTR2_EMPTY,
        CONSTR0_EMPTY,
    );
    out.push(BREAK);
}

fn write_cardano_purpose(out: &mut Vec<u8>, purpose: &ScriptPurpose) {
    match purpose {
        ScriptPurpose::Mint { policy_id } => {
            out.extend_from_slice(CONSTR0_OPEN);
            write_plutus_data_bytes(out, policy_id);
            out.push(BREAK);
        }
        ScriptPurpose::Spend { outref, .. } => {
            out.extend_from_slice(CONSTR1_OPEN);
            write_tx_out_ref(out, outref);
            out.push(BREAK);
        }
        ScriptPurpose::Observe { script_hash } => {
            out.extend_from_slice(CONSTR2_OPEN);
            out.extend_from_slice(CONSTR1_OPEN);
            write_plutus_data_bytes(out, script_hash);
            out.push(BREAK);
            out.push(BREAK);
        }
        ScriptPurpose::Receive { .. } => {
            unreachable!("Receiving scripts require MidgardV1 context");
        }
    }
}

fn write_midgard_purpose(out: &mut Vec<u8>, purpose: &ScriptPurpose) {
    match purpose {
        ScriptPurpose::Mint { policy_id } => {
            out.extend_from_slice(CONSTR0_OPEN);
            write_plutus_data_bytes(out, policy_id);
            out.push(BREAK);
        }
        ScriptPurpose::Spend {
            script_hash,
            outref,
        } => {
            out.extend_from_slice(CONSTR1_OPEN);
            write_plutus_data_bytes(out, script_hash);
            write_tx_out_ref(out, outref);
            out.push(BREAK);
        }
        ScriptPurpose::Observe { script_hash } => {
            out.extend_from_slice(CONSTR2_OPEN);
            write_plutus_data_bytes(out, script_hash);
            out.push(BREAK);
        }
        ScriptPurpose::Receive { script_hash } => {
            out.extend_from_slice(CONSTR3_OPEN);
            write_plutus_data_bytes(out, script_hash);
            out.push(BREAK);
        }
    }
}

fn write_redeemers(
    out: &mut Vec<u8>,
    redeemers: &[ScriptContextRedeemerEntry<'_>],
    encoding: AddressEncoding,
) {
    let count = if encoding == AddressEncoding::Cardano {
        redeemers
            .iter()
            .filter(|e| !matches!(e.purpose, ScriptPurpose::Receive { .. }))
            .count()
    } else {
        redeemers.len()
    };
    if count == 0 {
        out.push(EMPTY_MAP);
        return;
    }
    write_cbor_map_header(out, count);
    for entry in redeemers {
        if encoding == AddressEncoding::Cardano
            && matches!(entry.purpose, ScriptPurpose::Receive { .. })
        {
            continue;
        }
        if encoding == AddressEncoding::Cardano {
            write_cardano_purpose(out, entry.purpose);
        } else {
            write_midgard_purpose(out, entry.purpose);
        }
        out.extend_from_slice(entry.redeemer.data_cbor);
    }
}

fn write_withdrawals(out: &mut Vec<u8>, observers: &[[u8; 28]]) {
    if observers.is_empty() {
        out.push(EMPTY_MAP);
        return;
    }
    write_cbor_map_header(out, observers.len());
    for obs in observers {
        out.extend_from_slice(CONSTR1_OPEN);
        write_plutus_data_bytes(out, obs);
        out.push(BREAK);
        out.push(ZERO_INT);
    }
}

fn write_hash28_list(out: &mut Vec<u8>, hashes: &[[u8; 28]]) {
    if hashes.is_empty() {
        out.push(EMPTY_LIST);
        return;
    }
    out.push(OPEN_LIST);
    for h in hashes {
        write_plutus_data_bytes(out, h);
    }
    out.push(BREAK);
}

/// Encodes `PlutusV3 TxInfo` identically to `encodePlutusV3TxInfoCbor`.
pub fn encode_plutus_v3_tx_info_cbor(view: &ScriptContextView<'_>) -> Vec<u8> {
    let mut out = Vec::with_capacity(512);
    out.extend_from_slice(CONSTR0_OPEN);
    write_tx_inputs(&mut out, view.inputs, AddressEncoding::Cardano);
    write_tx_inputs(&mut out, view.reference_inputs, AddressEncoding::Cardano);
    write_tx_outputs(&mut out, view.outputs, AddressEncoding::Cardano);
    write_plutus_data_int(&mut out, view.fee as i128);
    write_mint(&mut out, view.mint);
    out.push(EMPTY_LIST);
    write_withdrawals(&mut out, view.observers);
    write_valid_range(&mut out, view);
    write_hash28_list(&mut out, view.signatories);
    write_redeemers(&mut out, view.redeemers, AddressEncoding::Cardano);
    out.push(EMPTY_MAP);
    write_plutus_data_bytes(&mut out, &view.tx_id);
    out.push(EMPTY_MAP);
    out.push(EMPTY_LIST);
    out.extend_from_slice(CONSTR1_EMPTY);
    out.extend_from_slice(CONSTR1_EMPTY);
    out.push(BREAK);
    out
}

/// Encodes `MidgardV1 TxInfo` identically to `encodeMidgardTxInfoCbor`.
pub fn encode_midgard_tx_info_cbor(view: &ScriptContextView<'_>) -> Vec<u8> {
    let mut out = Vec::with_capacity(512);
    out.extend_from_slice(CONSTR0_OPEN);
    write_tx_inputs(&mut out, view.inputs, AddressEncoding::Midgard);
    write_tx_inputs(&mut out, view.reference_inputs, AddressEncoding::Midgard);
    write_tx_outputs(&mut out, view.outputs, AddressEncoding::Midgard);
    write_plutus_data_int(&mut out, view.fee as i128);
    write_valid_range(&mut out, view);
    write_hash28_list(&mut out, view.observers);
    write_hash28_list(&mut out, view.signatories);
    write_mint(&mut out, view.mint);
    write_redeemers(&mut out, view.redeemers, AddressEncoding::Midgard);
    write_plutus_data_bytes(&mut out, &view.tx_id);
    out.push(BREAK);
    out
}

/// Encodes `PlutusV3 ScriptInfo` identically to `encodePlutusV3ScriptInfoCbor`.
pub fn encode_plutus_v3_script_info_cbor(
    view: &ScriptContextView<'_>,
    purpose: &ScriptPurpose,
) -> Vec<u8> {
    let mut out = Vec::with_capacity(64);
    if let ScriptPurpose::Spend { outref, .. } = purpose {
        out.extend_from_slice(CONSTR1_OPEN);
        write_tx_out_ref(&mut out, outref);
        let datum_cbor = view
            .inputs
            .iter()
            .find(|inp| inp.outref == *outref)
            .and_then(|inp| inp.output.inline_datum_cbor);
        match datum_cbor {
            None => out.extend_from_slice(CONSTR1_EMPTY),
            Some(cbor) => {
                out.extend_from_slice(CONSTR0_OPEN);
                out.extend_from_slice(cbor);
                out.push(BREAK);
            }
        }
        out.push(BREAK);
    } else {
        write_cardano_purpose(&mut out, purpose);
    }
    out
}

/// Encodes `MidgardV1 ScriptInfo` identically to `encodeMidgardScriptInfoCbor`.
pub fn encode_midgard_script_info_cbor(purpose: &ScriptPurpose) -> Vec<u8> {
    let mut out = Vec::with_capacity(64);
    write_midgard_purpose(&mut out, purpose);
    out
}
