use cardano/assets
use midgard/bridged_asset_v1

const policy_zero = #"00000000000000000000000000000000000000000000000000000000"

const policy_0a = #"0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a0a"

const policy_ab = #"abababababababababababababababababababababababababababab"

const policy_11 = #"11111111111111111111111111111111111111111111111111111111"

const policy_31 = #"31313131313131313131313131313131313131313131313131313131"

test matches_pinned_cross_language_vectors() {
  and {
    bridged_asset_v1.bridged_l2_policy_id(policy_zero) == #"6d8f5e9c4b67f98273b39947a2742a431512b3f550a8de210022b0bd",
    bridged_asset_v1.bridged_l2_policy_id(policy_0a) == #"5bb46454aaa53d31d8bef498a60c74b6f9e1b8836c5642bb6a389f6a",
    bridged_asset_v1.bridged_l2_policy_id(policy_ab) == #"2e8c608537505a9168620338c47316f10dac0b5969a58b9b89fb8338",
    bridged_asset_v1.bridged_l2_policy_id(policy_11) == #"38eebfa102a30424ba1fb095ed3e5da55f130de60c2fd706e82c0b91",
    bridged_asset_v1.bridged_l2_policy_id(policy_31) == #"79f145f1a5ed284fce4f255fcf4873744bb74552e619d1ed05b180c0",
  }
}

test projects_and_resorts_policies_preserving_cip68_asset_names_verbatim() {
  // L1 order: policy_0a < policy_ab; derived L2 order reverses: 0x2e.. < 0x5b..
  let cip68_ref = #"000643b04d696467617264"
  let cip68_user = #"000de1404d696467617264"
  let value = assets.from_lovelace(5_000_000)
    |> assets.add(policy_0a, cip68_user, 1)
    |> assets.add(policy_0a, cip68_ref, 1)
    |> assets.add(policy_ab, #"ff", 42)
  bridged_asset_v1.project_l1_non_ada_policies(value) == [
    Pair(bridged_asset_v1.bridged_l2_policy_id(policy_ab), [Pair(#"ff", 42)]),
    Pair(
      bridged_asset_v1.bridged_l2_policy_id(policy_0a),
      [Pair(cip68_ref, 1), Pair(cip68_user, 1)],
    ),
  ]
}

test projects_and_resorts_five_policies_in_ascending_l2_order() {
  // Derived L2 byte order:
  //   policy_ab (0x2e..) < policy_11 (0x38..) < policy_0a (0x5b..)
  //     < policy_zero (0x6d..) < policy_31 (0x79..)
  let value = assets.from_lovelace(5_000_000)
    |> assets.add(policy_zero, #"01", 1)
    |> assets.add(policy_0a, #"02", 2)
    |> assets.add(policy_11, #"03", 3)
    |> assets.add(policy_31, #"04", 4)
    |> assets.add(policy_ab, #"05", 5)
  bridged_asset_v1.project_l1_non_ada_policies(value) == [
    Pair(bridged_asset_v1.bridged_l2_policy_id(policy_ab), [Pair(#"05", 5)]),
    Pair(bridged_asset_v1.bridged_l2_policy_id(policy_11), [Pair(#"03", 3)]),
    Pair(bridged_asset_v1.bridged_l2_policy_id(policy_0a), [Pair(#"02", 2)]),
    Pair(bridged_asset_v1.bridged_l2_policy_id(policy_zero), [Pair(#"01", 1)]),
    Pair(bridged_asset_v1.bridged_l2_policy_id(policy_31), [Pair(#"04", 4)]),
  ]
}

test ada_only_projects_to_empty_non_ada_policies() {
  bridged_asset_v1.project_l1_non_ada_policies(assets.from_lovelace(2_000_000)) == []
}

test rejects_non_28_byte_l1_policy_id() fail {
  bridged_asset_v1.bridged_l2_policy_id(#"0a0a") == #""
}
