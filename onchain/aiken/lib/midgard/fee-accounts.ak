use aiken/crypto.{VerificationKeyHash}
use aiken/primitive/bytearray
use aiken_design_patterns/linked_list
use cardano/assets.{AssetName, PolicyId}
use cardano/transaction.{Output, OutputReference}
use midgard/common/types.{Empty}

pub const root_asset_name: AssetName = "MIDGARD_FEE_ACCOUNTS"

/// Short for "Midgard Fee Account". In hex: #"4d464545"
///
/// Must be at most 4 bytes so `node_asset_name_prefix || operator_vkey` (28 B)
/// fits in Cardano's 32-byte `AssetName` limit.
pub const node_asset_name_prefix: AssetName = "MFEE"

pub const node_asset_name_prefix_length: Int =
  bytearray.length(node_asset_name_prefix)

pub type NodeData {
  accrued_lovelace: Int,
}

pub type Datum =
  linked_list.Element<Empty, NodeData>

pub type SpendRedeemer {
  ListStateTransition
  CreditFees {
    credited_amount: Int,
    fee_account_output_index: Int,
    state_queue_mint_redeemer_index: Int,
  }
  ClaimFees { fee_account_output_index: Int }
}

pub type MintRedeemer {
  Init { output_index: Int }
  Deinit
  CreateAndCredit {
    operator: VerificationKeyHash,
    credited_amount: Int,
    anchor_element_output_index: Int,
    inserted_node_output_index: Int,
    state_queue_mint_redeemer_index: Int,
  }
  CloseEmptyAccount {
    anchor_element_input_outref: OutputReference,
    anchor_element_output_index: Int,
  }
}

pub fn element_output_has_no_reference_script(output: Output) -> Bool {
  output.reference_script == None
}

pub fn finalize_linked_list(
  eval: linked_list.ElementEval<Bool>,
  nft_policy_id: PolicyId,
) -> Bool {
  eval
    |> linked_list.run_element_with(
        nft_policy_id,
        root_asset_name,
        node_asset_name_prefix,
        node_asset_name_prefix_length,
      )
}
