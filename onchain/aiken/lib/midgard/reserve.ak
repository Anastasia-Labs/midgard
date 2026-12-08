use midgard/common/types.{ValuePairs}

/// Redeemers for the withdraw-zero `reserve_observer` rewarding validator.
/// Reserve spending UTxOs carry `NoDatum` and delegate unconditionally to this
/// observer (`Pair(Script(reserve_observer), 0)` in `tx.withdrawals`).
pub type ObserverRedeemer {
  DirectWithdrawal {
    hub_ref_input_index: Int,
    authorized_deficit: ValuePairs,
    reserve_output_indices: List<Int>,
  }
  ConsolidateReserve {
    hub_ref_input_index: Int,
    reserve_output_indices: List<Int>,
  }
}
