use aiken/crypto.{ScriptHash}
use midgard/common/types.{PosixTime}
use midgard/ledger_state

pub type DepositDatum {
  event: ledger_state.DepositEvent,
  inclusion_time: PosixTime,
  witness: ScriptHash,
}
