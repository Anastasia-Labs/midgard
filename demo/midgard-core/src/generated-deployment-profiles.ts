export const DEPLOYMENT_PROFILES = {
  mainnet: {
    name: "mainnet",
    network: "Mainnet",
    l1_finality: {
      confirmation_depth: 30,
      commit_event_depth: 2160,
      security_parameter: 2160,
      active_slot_coeff: "0.05",
      slot_length_ms: 1000,
    },
    timing: {
      block_maturity_ms: 604800000,
      ledger_retention_ms: 734400000,
      dispute_side_clock_ms: 86400000,
      dispute_max_validity_range_ms: 120000,
      dispute_resolution_allowance_ms: 21600000,
      operator_shift_ms: 3600000,
      registration_ms: 30000,
      event_wait_ms: 130080000,
      user_events_negligence_timeout_ms: 1800000,
      new_shift_inactivity_grace_period_ms: 1200000,
      max_validity_range_ms: 480000,
      max_event_validity_range_ms: 600000,
      da_small_response_window_ms: 3600000,
      da_full_response_window_ms: 172800000,
      da_challenge_window_ms: 86400000,
      da_slash_grace_ms: 172800000,
      da_bond_withdraw_delay_ms: 778080000,
    },
    da_bond: {
      da_bond_lovelace: 100000000000,
      da_slash_penalty_lovelace: 25000000000,
      da_bond_min_top_up_lovelace: 1000000000,
      da_bond_pool_floor_lovelace: 5000000,
      challenge_record_lovelace: 27000000,
    },
    limits: {
      max_bisection_rounds: 32,
      max_inactivity_strikes: 5,
      coins_per_utxo_byte: 4310,
      max_dispute_move_fee_lovelace: 1200000,
      fraud_proof_output_lovelace: 2000000,
    },
    economics: {
      profile: "mainnet-launch-v1",
      requiredBondLovelace: 100000000000,
      slashingPenaltyLovelace: 25000000000,
      inactivitySlashingPenaltyLovelace: 10000000000,
      fraudProverRewardLovelace: 75000000000,
      proverCollateralFloorLovelace: 5000000,
    },
    protocol_treasury_native_script: {
      type: "atLeast",
      required: 2,
      scripts: [
        {
          type: "sig",
          keyHash: "706c616365686f6c6465723a74726573000000000000000000000001",
        },
        {
          type: "sig",
          keyHash: "706c616365686f6c6465723a74726573000000000000000000000002",
        },
        {
          type: "sig",
          keyHash: "706c616365686f6c6465723a74726573000000000000000000000003",
        },
      ],
    },
    allow_lists: {
      operators: ["706c616365686f6c6465723a6f706572000000000000000000000001"],
    },
    excluded_fraud_proof_categories: [
      "validationTraceDispute",
      "executionSourceScriptDecoding",
      "receivePurposeLanguage",
      "unusedScriptWitness",
      "missingScriptSource",
      "missingRedeemer",
      "unusedRedeemer",
      "executionNativeScriptInvalid",
      "scriptIntegrityHashMismatch",
      "distinctAssetAccumulationLimit",
    ],
  },
  "preprod-public": {
    name: "preprod-public",
    network: "Preprod",
    l1_finality: {
      confirmation_depth: 30,
      commit_event_depth: 22,
      security_parameter: 2160,
      active_slot_coeff: "0.05",
      slot_length_ms: 1000,
    },
    timing: {
      block_maturity_ms: 604800000,
      ledger_retention_ms: 734400000,
      dispute_side_clock_ms: 86400000,
      dispute_max_validity_range_ms: 120000,
      dispute_resolution_allowance_ms: 21600000,
      operator_shift_ms: 3600000,
      registration_ms: 30000,
      event_wait_ms: 1800000,
      user_events_negligence_timeout_ms: 1800000,
      new_shift_inactivity_grace_period_ms: 1200000,
      max_validity_range_ms: 480000,
      max_event_validity_range_ms: 600000,
      da_small_response_window_ms: 3600000,
      da_full_response_window_ms: 172800000,
      da_challenge_window_ms: 86400000,
      da_slash_grace_ms: 172800000,
      da_bond_withdraw_delay_ms: 778080000,
    },
    da_transport: {
      retention_days: 15,
    },
    da_bond: {
      da_bond_lovelace: 1000000000,
      da_slash_penalty_lovelace: 250000000,
      da_bond_min_top_up_lovelace: 10000000,
      da_bond_pool_floor_lovelace: 5000000,
      challenge_record_lovelace: 27000000,
    },
    limits: {
      max_bisection_rounds: 32,
      max_inactivity_strikes: 5,
      coins_per_utxo_byte: 4310,
      max_dispute_move_fee_lovelace: 1200000,
      fraud_proof_output_lovelace: 2000000,
    },
    economics: {
      profile: "public-preprod-launch-v1",
      requiredBondLovelace: 1000000000,
      slashingPenaltyLovelace: 250000000,
      inactivitySlashingPenaltyLovelace: 100000000,
      fraudProverRewardLovelace: 750000000,
      proverCollateralFloorLovelace: 5000000,
    },
    protocol_treasury_native_script: {
      type: "atLeast",
      required: 2,
      scripts: [
        {
          type: "sig",
          keyHash: "f1fb1abc10fc4d90b367c7f994b87aeeb4db60fa8a42ee43a159256c",
        },
        {
          type: "sig",
          keyHash: "9ac54f4b18dcdbaeb981b9acbb4e79b590315eb508a08b3a50509cb9",
        },
        {
          type: "sig",
          keyHash: "65a0683b5ca28e4a8fed2b5a443210741faad5ed43802d20fd329a53",
        },
      ],
    },
    allow_lists: {
      operators: [
        "041388eef29da389e7b9dac19509ef8ac95a398a9909991a4326d424",
        "089282d30b55fee0d97ad5c24034a6d7afd390a59f7a467379afc5bf",
        "4189f341bddd0c74ecb4f5a1ddae8653ee204be022fe530e2f65a6a6",
        "f9e6484e0ef75bb127589916d54920cdeec2ee0f3d43e8d320f5e7f3",
      ],
    },
    excluded_fraud_proof_categories: [],
  },
  "preprod-rehearsal": {
    name: "preprod-rehearsal",
    network: "Preprod",
    l1_finality: {
      confirmation_depth: 30,
      commit_event_depth: 22,
      security_parameter: 2160,
      active_slot_coeff: "0.05",
      slot_length_ms: 1000,
    },
    timing: {
      block_maturity_ms: 604800000,
      ledger_retention_ms: 734400000,
      dispute_side_clock_ms: 86400000,
      dispute_max_validity_range_ms: 120000,
      dispute_resolution_allowance_ms: 21600000,
      operator_shift_ms: 3600000,
      registration_ms: 30000,
      event_wait_ms: 1800000,
      user_events_negligence_timeout_ms: 1800000,
      new_shift_inactivity_grace_period_ms: 1200000,
      max_validity_range_ms: 480000,
      max_event_validity_range_ms: 600000,
      da_small_response_window_ms: 3600000,
      da_full_response_window_ms: 172800000,
      da_challenge_window_ms: 86400000,
      da_slash_grace_ms: 172800000,
      da_bond_withdraw_delay_ms: 778080000,
    },
    da_transport: {
      retention_days: 15,
    },
    da_bond: {
      da_bond_lovelace: 500000000,
      da_slash_penalty_lovelace: 100000000,
      da_bond_min_top_up_lovelace: 5000000,
      da_bond_pool_floor_lovelace: 5000000,
      challenge_record_lovelace: 27000000,
    },
    limits: {
      max_bisection_rounds: 32,
      max_inactivity_strikes: 5,
      coins_per_utxo_byte: 4310,
      max_dispute_move_fee_lovelace: 1200000,
      fraud_proof_output_lovelace: 2000000,
    },
    economics: {
      profile: "bounded-acceptance-v1",
      requiredBondLovelace: 900000000,
      slashingPenaltyLovelace: 500000000,
      inactivitySlashingPenaltyLovelace: 100000000,
      fraudProverRewardLovelace: 400000000,
      proverCollateralFloorLovelace: 5000000,
    },
    protocol_treasury_native_script: {
      type: "atLeast",
      required: 2,
      scripts: [
        {
          type: "sig",
          keyHash: "f1fb1abc10fc4d90b367c7f994b87aeeb4db60fa8a42ee43a159256c",
        },
        {
          type: "sig",
          keyHash: "9ac54f4b18dcdbaeb981b9acbb4e79b590315eb508a08b3a50509cb9",
        },
        {
          type: "sig",
          keyHash: "65a0683b5ca28e4a8fed2b5a443210741faad5ed43802d20fd329a53",
        },
      ],
    },
    allow_lists: {
      operators: [
        "041388eef29da389e7b9dac19509ef8ac95a398a9909991a4326d424",
        "089282d30b55fee0d97ad5c24034a6d7afd390a59f7a467379afc5bf",
        "4189f341bddd0c74ecb4f5a1ddae8653ee204be022fe530e2f65a6a6",
        "f9e6484e0ef75bb127589916d54920cdeec2ee0f3d43e8d320f5e7f3",
      ],
    },
    excluded_fraud_proof_categories: [],
  },
  "preprod-testing": {
    name: "preprod-testing",
    network: "Preprod",
    l1_finality: {
      confirmation_depth: 10,
      commit_event_depth: 3,
      security_parameter: 2160,
      active_slot_coeff: "0.05",
      slot_length_ms: 1000,
    },
    timing: {
      block_maturity_ms: 900000,
      ledger_retention_ms: 900000,
      dispute_side_clock_ms: 3600000,
      dispute_max_validity_range_ms: 20000,
      dispute_resolution_allowance_ms: 900000,
      operator_shift_ms: 1800000,
      registration_ms: 30000,
      event_wait_ms: 300000,
      user_events_negligence_timeout_ms: 1200000,
      new_shift_inactivity_grace_period_ms: 480000,
      max_validity_range_ms: 480000,
      max_event_validity_range_ms: 600000,
      da_small_response_window_ms: 880000,
      da_full_response_window_ms: 880000,
      da_challenge_window_ms: 720000,
      da_slash_grace_ms: 300000,
      da_bond_withdraw_delay_ms: 2380000,
    },
    da_bond: {
      da_bond_lovelace: 500000000,
      da_slash_penalty_lovelace: 100000000,
      da_bond_min_top_up_lovelace: 5000000,
      da_bond_pool_floor_lovelace: 5000000,
      challenge_record_lovelace: 27000000,
    },
    limits: {
      max_bisection_rounds: 32,
      max_inactivity_strikes: 5,
      coins_per_utxo_byte: 4310,
      max_dispute_move_fee_lovelace: 1200000,
      fraud_proof_output_lovelace: 2000000,
    },
    economics: {
      profile: "bounded-acceptance-v1",
      requiredBondLovelace: 900000000,
      slashingPenaltyLovelace: 500000000,
      inactivitySlashingPenaltyLovelace: 100000000,
      fraudProverRewardLovelace: 400000000,
      proverCollateralFloorLovelace: 5000000,
    },
    protocol_treasury_native_script: {
      type: "atLeast",
      required: 2,
      scripts: [
        {
          type: "sig",
          keyHash: "706c616365686f6c6465723a74726573000000000000000000000001",
        },
        {
          type: "sig",
          keyHash: "706c616365686f6c6465723a74726573000000000000000000000002",
        },
        {
          type: "sig",
          keyHash: "706c616365686f6c6465723a74726573000000000000000000000003",
        },
      ],
    },
    allow_lists: {
      operators: null,
    },
    excluded_fraud_proof_categories: ["validationTraceDispute"],
  },
  "local-devnet-testing": {
    name: "local-devnet-testing",
    network: "Custom",
    l1_finality: {
      confirmation_depth: 10,
      commit_event_depth: 3,
      security_parameter: 2160,
      active_slot_coeff: "0.05",
      slot_length_ms: 1000,
    },
    timing: {
      block_maturity_ms: 900000,
      ledger_retention_ms: 900000,
      dispute_side_clock_ms: 3600000,
      dispute_max_validity_range_ms: 20000,
      dispute_resolution_allowance_ms: 900000,
      operator_shift_ms: 1800000,
      registration_ms: 30000,
      event_wait_ms: 300000,
      user_events_negligence_timeout_ms: 1200000,
      new_shift_inactivity_grace_period_ms: 480000,
      max_validity_range_ms: 480000,
      max_event_validity_range_ms: 600000,
      da_small_response_window_ms: 880000,
      da_full_response_window_ms: 880000,
      da_challenge_window_ms: 720000,
      da_slash_grace_ms: 300000,
      da_bond_withdraw_delay_ms: 2380000,
    },
    da_bond: {
      da_bond_lovelace: 500000000,
      da_slash_penalty_lovelace: 100000000,
      da_bond_min_top_up_lovelace: 5000000,
      da_bond_pool_floor_lovelace: 5000000,
      challenge_record_lovelace: 27000000,
    },
    limits: {
      max_bisection_rounds: 32,
      max_inactivity_strikes: 5,
      coins_per_utxo_byte: 4310,
      max_dispute_move_fee_lovelace: 1200000,
      fraud_proof_output_lovelace: 2000000,
    },
    economics: {
      profile: "bounded-acceptance-v1",
      requiredBondLovelace: 900000000,
      slashingPenaltyLovelace: 500000000,
      inactivitySlashingPenaltyLovelace: 100000000,
      fraudProverRewardLovelace: 400000000,
      proverCollateralFloorLovelace: 5000000,
    },
    protocol_treasury_native_script: {
      type: "atLeast",
      required: 2,
      scripts: [
        {
          type: "sig",
          keyHash: "706c616365686f6c6465723a74726573000000000000000000000001",
        },
        {
          type: "sig",
          keyHash: "706c616365686f6c6465723a74726573000000000000000000000002",
        },
        {
          type: "sig",
          keyHash: "706c616365686f6c6465723a74726573000000000000000000000003",
        },
      ],
    },
    allow_lists: {
      operators: null,
    },
    excluded_fraud_proof_categories: ["validationTraceDispute"],
  },
  "local-devnet-dispute-testing": {
    name: "local-devnet-dispute-testing",
    network: "Custom",
    l1_finality: {
      confirmation_depth: 10,
      commit_event_depth: 3,
      security_parameter: 2160,
      active_slot_coeff: "0.05",
      slot_length_ms: 1000,
    },
    timing: {
      block_maturity_ms: 259200000,
      ledger_retention_ms: 259200000,
      dispute_side_clock_ms: 6460000,
      dispute_max_validity_range_ms: 120000,
      dispute_resolution_allowance_ms: 7220000,
      operator_shift_ms: 1800000,
      registration_ms: 30000,
      event_wait_ms: 880000,
      user_events_negligence_timeout_ms: 1200000,
      new_shift_inactivity_grace_period_ms: 480000,
      max_validity_range_ms: 480000,
      max_event_validity_range_ms: 600000,
      da_small_response_window_ms: 880000,
      da_full_response_window_ms: 880000,
      da_challenge_window_ms: 1960000,
      da_slash_grace_ms: 300000,
      da_bond_withdraw_delay_ms: 259980000,
    },
    da_bond: {
      da_bond_lovelace: 500000000,
      da_slash_penalty_lovelace: 100000000,
      da_bond_min_top_up_lovelace: 5000000,
      da_bond_pool_floor_lovelace: 5000000,
      challenge_record_lovelace: 27000000,
    },
    limits: {
      max_bisection_rounds: 32,
      max_inactivity_strikes: 5,
      coins_per_utxo_byte: 4310,
      max_dispute_move_fee_lovelace: 1200000,
      fraud_proof_output_lovelace: 2000000,
    },
    economics: {
      profile: "bounded-acceptance-v1",
      requiredBondLovelace: 900000000,
      slashingPenaltyLovelace: 500000000,
      inactivitySlashingPenaltyLovelace: 100000000,
      fraudProverRewardLovelace: 400000000,
      proverCollateralFloorLovelace: 5000000,
    },
    protocol_treasury_native_script: {
      type: "atLeast",
      required: 2,
      scripts: [
        {
          type: "sig",
          keyHash: "706c616365686f6c6465723a74726573000000000000000000000001",
        },
        {
          type: "sig",
          keyHash: "706c616365686f6c6465723a74726573000000000000000000000002",
        },
        {
          type: "sig",
          keyHash: "706c616365686f6c6465723a74726573000000000000000000000003",
        },
      ],
    },
    allow_lists: {
      operators: null,
    },
    excluded_fraud_proof_categories: [],
  },
  "preprod-emulator-testing": {
    name: "preprod-emulator-testing",
    network: "Preprod",
    l1_finality: {
      confirmation_depth: 3,
      commit_event_depth: 8,
      security_parameter: 2160,
      active_slot_coeff: "0.05",
      slot_length_ms: 1000,
    },
    timing: {
      block_maturity_ms: 259200000,
      ledger_retention_ms: 259200000,
      dispute_side_clock_ms: 3600000,
      dispute_max_validity_range_ms: 20000,
      dispute_resolution_allowance_ms: 900000,
      operator_shift_ms: 1800000,
      registration_ms: 30000,
      event_wait_ms: 600000,
      user_events_negligence_timeout_ms: 1200000,
      new_shift_inactivity_grace_period_ms: 480000,
      max_validity_range_ms: 480000,
      max_event_validity_range_ms: 600000,
      da_small_response_window_ms: 720000,
      da_full_response_window_ms: 840000,
      da_challenge_window_ms: 1800000,
      da_slash_grace_ms: 300000,
      da_bond_withdraw_delay_ms: 259980000,
    },
    da_bond: {
      da_bond_lovelace: 500000000,
      da_slash_penalty_lovelace: 100000000,
      da_bond_min_top_up_lovelace: 5000000,
      da_bond_pool_floor_lovelace: 5000000,
      challenge_record_lovelace: 27000000,
    },
    limits: {
      max_bisection_rounds: 32,
      max_inactivity_strikes: 5,
      coins_per_utxo_byte: 4310,
      max_dispute_move_fee_lovelace: 1200000,
      fraud_proof_output_lovelace: 2000000,
    },
    economics: {
      profile: "bounded-acceptance-v1",
      requiredBondLovelace: 900000000,
      slashingPenaltyLovelace: 500000000,
      inactivitySlashingPenaltyLovelace: 100000000,
      fraudProverRewardLovelace: 400000000,
      proverCollateralFloorLovelace: 5000000,
    },
    protocol_treasury_native_script: {
      type: "atLeast",
      required: 2,
      scripts: [
        {
          type: "sig",
          keyHash: "706c616365686f6c6465723a74726573000000000000000000000001",
        },
        {
          type: "sig",
          keyHash: "706c616365686f6c6465723a74726573000000000000000000000002",
        },
        {
          type: "sig",
          keyHash: "706c616365686f6c6465723a74726573000000000000000000000003",
        },
      ],
    },
    allow_lists: {
      operators: null,
    },
    excluded_fraud_proof_categories: [],
  },
  "preprod-emulator-curated": {
    name: "preprod-emulator-curated",
    network: "Preprod",
    l1_finality: {
      confirmation_depth: 3,
      commit_event_depth: 8,
      security_parameter: 2160,
      active_slot_coeff: "0.05",
      slot_length_ms: 1000,
    },
    timing: {
      block_maturity_ms: 259200000,
      ledger_retention_ms: 259200000,
      dispute_side_clock_ms: 3600000,
      dispute_max_validity_range_ms: 20000,
      dispute_resolution_allowance_ms: 900000,
      operator_shift_ms: 1800000,
      registration_ms: 30000,
      event_wait_ms: 600000,
      user_events_negligence_timeout_ms: 1200000,
      new_shift_inactivity_grace_period_ms: 480000,
      max_validity_range_ms: 480000,
      max_event_validity_range_ms: 600000,
      da_small_response_window_ms: 720000,
      da_full_response_window_ms: 840000,
      da_challenge_window_ms: 1800000,
      da_slash_grace_ms: 300000,
      da_bond_withdraw_delay_ms: 259980000,
    },
    da_bond: {
      da_bond_lovelace: 500000000,
      da_slash_penalty_lovelace: 100000000,
      da_bond_min_top_up_lovelace: 5000000,
      da_bond_pool_floor_lovelace: 5000000,
      challenge_record_lovelace: 27000000,
    },
    limits: {
      max_bisection_rounds: 32,
      max_inactivity_strikes: 5,
      coins_per_utxo_byte: 4310,
      max_dispute_move_fee_lovelace: 1200000,
      fraud_proof_output_lovelace: 2000000,
    },
    economics: {
      profile: "bounded-acceptance-v1",
      requiredBondLovelace: 900000000,
      slashingPenaltyLovelace: 500000000,
      inactivitySlashingPenaltyLovelace: 100000000,
      fraudProverRewardLovelace: 400000000,
      proverCollateralFloorLovelace: 5000000,
    },
    protocol_treasury_native_script: {
      type: "atLeast",
      required: 2,
      scripts: [
        {
          type: "sig",
          keyHash: "706c616365686f6c6465723a74726573000000000000000000000001",
        },
        {
          type: "sig",
          keyHash: "706c616365686f6c6465723a74726573000000000000000000000002",
        },
        {
          type: "sig",
          keyHash: "706c616365686f6c6465723a74726573000000000000000000000003",
        },
      ],
    },
    allow_lists: {
      operators: ["8372d26e23e36568f931b8e3a418ca29dc545054f017548733c78198"],
    },
    excluded_fraud_proof_categories: [],
  },
} as const;

export const DEPLOYMENT_PROFILE_DIGESTS = {
  mainnet: "035a3b4854a4f0ed177342ba3f09d3d5ed59663eb6f0d15148faf9b5930967cd",
  "preprod-public":
    "6e88b99ecbb8ee1d0cea337572df41e1f04008a6cd96e1ef384d61abba68baba",
  "preprod-rehearsal":
    "929bf29fd41dd329ee002cff39c4b61280643339612f7c1b7e6a95cab65a4537",
  "preprod-testing":
    "77424a4246d0ebe1ef7d33268a5bcabd01095a3ae595a9e5ded41293961a1616",
  "local-devnet-testing":
    "520218d0d2b4c17614ab351db1291382bd43aa45eb82d864631d237b516389f7",
  "local-devnet-dispute-testing":
    "983475a001799f5aeaf190f59e03a8ee66f57e2ab560f882b946c017acc562d7",
  "preprod-emulator-testing":
    "a53338f9d39bb3c6ce68e86969f44f828f405aee190b3c4988eb76a9a5ee10b0",
  "preprod-emulator-curated":
    "a5ff74cf3e2c2273693db9d20bee31803c7b5c8fdef1c4fc5a01e22af4a29b06",
} as const;

export const DEPLOYMENT_MANIFEST_ECONOMICS_BY_PROFILE = {
  "mainnet-launch-v1": {
    profile: "mainnet-launch-v1",
    requiredBondLovelace: 100000000000,
    slashingPenaltyLovelace: 25000000000,
    inactivitySlashingPenaltyLovelace: 10000000000,
    fraudProverRewardLovelace: 75000000000,
    proverCollateralFloorLovelace: 5000000,
  },
  "public-preprod-launch-v1": {
    profile: "public-preprod-launch-v1",
    requiredBondLovelace: 1000000000,
    slashingPenaltyLovelace: 250000000,
    inactivitySlashingPenaltyLovelace: 100000000,
    fraudProverRewardLovelace: 750000000,
    proverCollateralFloorLovelace: 5000000,
  },
  "bounded-acceptance-v1": {
    profile: "bounded-acceptance-v1",
    requiredBondLovelace: 900000000,
    slashingPenaltyLovelace: 500000000,
    inactivitySlashingPenaltyLovelace: 100000000,
    fraudProverRewardLovelace: 400000000,
    proverCollateralFloorLovelace: 5000000,
  },
} as const;

/** The profiles deployed as public releases (`productionProfileNames`). */
export const PRODUCTION_DEPLOYMENT_PROFILE_NAMES = [
  "mainnet",
  "preprod-public",
  "preprod-rehearsal",
] as const;

/** The least span from planning a commit to its TTL (`deployment-profiles.mjs`). */
export const COMMIT_TTL_FUTURE_BUFFER_MS = 30000;

/** `user_events_witness_script_prefix`, the same in every profile's Plutarch pin set. */
export const USER_EVENT_WITNESS_SCRIPT_PREFIX =
  "59019e0101003323232229937540032200148a40064526eaa4006440049148015ad6c9baa00491194c801e4dd5000c88cdc3999918008009114800c8a400a45266e3cdd70010036600200f006801a00e9bad001290000dd7006999918008009114800c8a400a45266e3cdd70010036600200f006801a00e9bab001297adef6c601bae9004910010dd5ccc9baa00b91000a452003229001914800c880042440049002a40053370290002400464cc030dd6c8014880086eb24cc035200a93754013220014880092290019149baa0049149baa00491499b8700448002943266e1c0092002a50c9980b4801c880092003220025284cdd780480400c9baa001914998071bad9004910010dd6499807a401526ea802e440029100124526ea800a45266e1c0192002a50c99b8700248002942660292003220024802c8800805a9326400e44002910010045266e24009200099801801000c004af608a4dd500148a4dd5001c8a4cdc38020015284cdc79bae9003910010dd74800c8800813001225820";

/** The delegated verifier script hashes pinned in `config/deployments/plutarch-pins.json`. */
export const VERIFIER_SCRIPT_HASHES = Object.freeze({
  plutarch_phas_validator_hash:
    "a029987312daca167e07e00757d3d0fcce4eec9fd2749688c0873167",
  plutarch_pexcludes_validator_hash:
    "ca1f82c88773202315534a632b127ff45395f58f56f6c35b569b2dcb",
  mpf_chunked_verify_validator_hash:
    "94fbb5f9694853a93fa8b005c2e3d1cab33f83fcb3cd31c84a85a7c4",
} as const);

export const SELECTED_DEPLOYMENT_PROFILE =
  DEPLOYMENT_PROFILES["preprod-testing"];
export const SELECTED_DEPLOYMENT_PROFILE_DIGEST =
  DEPLOYMENT_PROFILE_DIGESTS["preprod-testing"];
const freezeNativeScript = (script: object): void => {
  for (const child of Object.values(script) as unknown[])
    if (typeof child === "object" && child !== null) freezeNativeScript(child);
  Object.freeze(script);
};
for (const profile of Object.values(DEPLOYMENT_PROFILES)) {
  if ("da_transport" in profile) Object.freeze(profile.da_transport);
  Object.freeze(profile.l1_finality);
  Object.freeze(profile.timing);
  Object.freeze(profile.da_bond);
  Object.freeze(profile.limits);
  Object.freeze(profile.economics);
  freezeNativeScript(profile.protocol_treasury_native_script);
  for (const keys of Object.values(profile.allow_lists))
    if (keys !== null) Object.freeze(keys);
  Object.freeze(profile.allow_lists);
  Object.freeze(profile.excluded_fraud_proof_categories);
  Object.freeze(profile);
}
Object.freeze(DEPLOYMENT_PROFILES);
Object.freeze(DEPLOYMENT_PROFILE_DIGESTS);
for (const economics of Object.values(DEPLOYMENT_MANIFEST_ECONOMICS_BY_PROFILE))
  Object.freeze(economics);
Object.freeze(DEPLOYMENT_MANIFEST_ECONOMICS_BY_PROFILE);
Object.freeze(PRODUCTION_DEPLOYMENT_PROFILE_NAMES);
