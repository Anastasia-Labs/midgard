//// Event-history temporal predicates. Inputs named authenticated must come
//// from canonical state-queue or list authentication at their call site.
//// These predicates do not turn an off-chain timestamp into L1 authority.

use midgard/ledger_state.{block_maturity_duration_v1}

pub fn eligible(inclusion_time: Int, start_time: Int, end_time: Int) -> Bool {
  and {
    start_time >= 0,
    start_time < end_time,
    start_time < inclusion_time,
    inclusion_time <= end_time,
  }
}

/// Capture after the entire accused interval. This is the coverage half: it
/// reads the header's `end_time` (what the block covers). The finite inclusive
/// bounds must be derived from the actual transaction.
pub fn captured_after_coverage(header_end: Int, lower: Int, upper: Int) -> Bool {
  and {
    header_end >= 0,
    header_end < lower,
    lower <= upper,
  }
}

/// Coverage half plus a clock half: capture before the block's earliest
/// merge. The clock half reads the node's commit time `block_time`, from which
/// merge maturity runs, so a catch-up block whose interval ended long before
/// its commit stays provable for the whole maturity period. Every committed
/// node has `end_time <= block_time`.
pub fn capture_permitted(
  header_end: Int,
  block_time: Int,
  lower: Int,
  upper: Int,
) -> Bool {
  and {
    captured_after_coverage(header_end, lower, upper),
    upper < block_time + block_maturity_duration_v1,
  }
}

/// Finalized interval authority (`ConfirmedState.end_time`) is required for
/// deposit absorption and alongside MMR membership for withdrawal settlement.
/// A later block reusing an ID does not establish that an order's actual
/// eligibility interval has finalized.
pub fn retirement_permitted(
  inclusion_time: Int,
  authenticated_finalized_end: Int,
) -> Bool {
  and {
    inclusion_time > 0,
    inclusion_time <= authenticated_finalized_end,
  }
}

/// Proposed bounded observation protection. Every node mutation must require
/// its actual lower bound >= the previous protection bound and set every
/// produced node's protection to its upper bound + the deployment duration.
/// Thus an adversarial replacement creates a fresh capture opportunity. The
/// duration is not fixed until deployed-parameter fit and timing measurements.
pub fn mutation_permitted(protected_until: Int, lower: Int) -> Bool {
  protected_until <= lower
}
