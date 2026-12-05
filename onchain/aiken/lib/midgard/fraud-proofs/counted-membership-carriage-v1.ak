//// One counted opening, using the existing single-claim direct/published
//// membership verifier. Count/domain/key/value authority never comes from an
//// empty inline proof or a publication label.

use cardano/transaction.{Redeemer, ScriptPurpose}
use env
use midgard/fraud_proofs/common.{MembershipCarriage, verify_membership_carried}
use midgard/transition_trace.{RootDomain, commit_counted_root}

pub type CarriedCountedMembershipV1<key, value> {
  phas_root: ByteArray,
  key: key,
  value: value,
  carriage: MembershipCarriage,
}

/// At most one call per L1 transaction: the existing merkelized withdrawal
/// must carry this exact claim. Separate physical event and transition steps
/// preserve that authority and the maximum proof-carriage envelope.
pub fn verify_carried_counted_membership_v1(
  witness: CarriedCountedMembershipV1<key, value>,
  expected_domain: RootDomain,
  expected_root: ByteArray,
  expected_count: Int,
  key_bytes: ByteArray,
  value_bytes: ByteArray,
  redeemers: Pairs<ScriptPurpose, Redeemer>,
) -> Bool {
  let CarriedCountedMembershipV1 { phas_root, carriage, .. } = witness
  and {
    expected_count > 0,
    // A positive count leaves only the non-empty branch of
    // `transition_trace.counted_root_is_consistent`: `phas_root` must be
    // non-empty, and the counted-root equality (a hash over a non-empty
    // preimage) already rules out the empty root.
    phas_root != env.empty_merkle_tree_root,
    expected_root == commit_counted_root(
      expected_domain,
      phas_root,
      expected_count,
    ),
    verify_membership_carried(
      carriage,
      phas_root,
      key_bytes,
      value_bytes,
      redeemers,
    ),
  }
}
