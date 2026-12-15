use midgard/ledger_state.{WithdrawalEvent}
use midgard/user_events

pub type Datum =
  user_events.OptimisticDatum<WithdrawalEvent>
