import {
  ActiveOperatorDatum,
  ActiveOperatorMintRedeemer,
  ActiveOperatorSpendRedeemer,
  OperatorRemovalSchedulerSync,
  SlashingArguments,
  SlashingReason,
} from "../src/active-operators.js";
import { LinkedListDatum } from "../src/linked-list.js";
import {
  EventBlockProofDataSchema,
  MmrAppendWitnessDataSchema,
} from "../src/mmr.js";
import {
  DuplicateOperatorStatus,
  RegisteredOperatorDatum,
  RegisteredOperatorMintRedeemer,
} from "../src/registered-operators.js";
import { ReserveObserverRedeemer } from "../src/reserve.js";
import {
  RetiredOperatorDatum,
  RetiredOperatorMintRedeemer,
} from "../src/retired-operators.js";
import { DepositDatum } from "../src/user-events/deposit.js";
import {
  UserEventMintRedeemer,
  UserEventWitnessPublishRedeemer,
} from "../src/user-events/internals.js";
import { WithdrawalOrderDatum } from "../src/user-events/withdrawal.js";
import {
  ACTIVE_OPERATOR_DATUM,
  activeOperatorData,
  DEPOSIT_DATUM,
  EMPTY_VALUE,
  emptyOperatorRootData,
  EVENT_BLOCK_PROOF,
  H28_A,
  H28_B,
  LOST_DEFENSE_SLASHING_REASON,
  MMR_APPEND_WITNESS,
  OUTPUT_REFERENCE,
  REGISTERED_OPERATOR_DATUM,
  registeredOperatorData,
  RETIRED_OPERATOR_DATUM,
  retiredOperatorData,
  SLASHING_ARGUMENTS,
  type Vector,
  WITHDRAWAL_DATUM,
} from "./event-abi.withdrawal-datum.js";

export const vectors: readonly Vector[] = [
  {
    label: "user event mint authenticate tag0/4",
    value: {
      AuthenticateEvent: {
        nonce_input_index: 1n,
        event_output_index: 2n,
        hub_ref_input_index: 3n,
        witness_registration_redeemer_index: 4n,
      },
    },
    schema: UserEventMintRedeemer,
  },
  {
    label: "user event mint burn tag1/2",
    value: {
      BurnEventNFT: {
        nonce_asset_name: "aa",
        witness_unregistration_redeemer_index: 1n,
      },
    },
    schema: UserEventMintRedeemer,
  },
  {
    label: "user event witness mint or burn tag0/1",
    value: {
      MintOrBurn: {
        targetPolicy: "aa",
      },
    },
    schema: UserEventWitnessPublishRedeemer,
  },
  {
    label: "user event witness register tag1/1",
    value: {
      RegisterToProveNotRegistered: {
        registrationCertificateIndex: 1n,
      },
    },
    schema: UserEventWitnessPublishRedeemer,
  },
  {
    label: "user event witness unregister tag2/1",
    value: {
      UnregisterToProveNotRegistered: {
        registrationCertificateIndex: 1n,
      },
    },
    schema: UserEventWitnessPublishRedeemer,
  },
  {
    label: "deposit datum record/3",
    value: DEPOSIT_DATUM,
    schema: DepositDatum,
  },
  {
    label: "withdrawal datum record/5",
    value: WITHDRAWAL_DATUM,
    schema: WithdrawalOrderDatum,
  },
  {
    label: "reserve observer direct withdrawal tag0/3",
    value: {
      DirectWithdrawal: {
        hub_ref_input_index: 1n,
        authorized_deficit: EMPTY_VALUE,
        reserve_output_indices: [0n, 2n],
      },
    },
    schema: ReserveObserverRedeemer,
  },
  {
    label: "reserve observer consolidate tag1/2",
    value: {
      ConsolidateReserve: {
        hub_ref_input_index: 1n,
        reserve_output_indices: [0n],
      },
    },
    schema: ReserveObserverRedeemer,
  },
  {
    label: "slashing reason state tag0/1",
    value: {
      SlashOperatorForBadState: {
        state_queue_redeemer_index: 1n,
      },
    },
    schema: SlashingReason,
  },
  {
    label: "slashing reason lost defense tag1/1",
    value: LOST_DEFENSE_SLASHING_REASON,
    schema: SlashingReason,
  },
  {
    label: "slashing arguments record/5",
    value: SLASHING_ARGUMENTS,
    schema: SlashingArguments,
  },
  {
    label: "operator scheduler sync inactive tag0/1",
    value: {
      ShowOperatorIsInactive: {
        scheduler_ref_input_index: 1n,
      },
    },
    schema: OperatorRemovalSchedulerSync,
  },
  {
    label: "operator scheduler sync advancing tag1/4",
    value: {
      ShowSchedulerIsAdvancing: {
        scheduler_input_index: 1n,
        scheduler_redeemer_index: 2n,
        removing_operators_anchor_element_key: "aa",
        removing_operator_is_the_last_member: true,
      },
    },
    schema: OperatorRemovalSchedulerSync,
  },
  {
    label: "active operator spend list transition tag0/0",
    value: "ListStateTransition",
    schema: ActiveOperatorSpendRedeemer,
  },
  {
    label: "active operator spend update state tag1/5",
    value: {
      UpdateBondHoldNewState: {
        active_operator: H28_A,
        active_node_input_index: 1n,
        active_node_output_index: 2n,
        hub_oracle_ref_input_index: 3n,
        state_queue_redeemer_index: 4n,
      },
    },
    schema: ActiveOperatorSpendRedeemer,
  },
  {
    label: "active operator spend strike tag2/7",
    value: {
      StrikeForInactivity: {
        active_node_input_index: 1n,
        active_node_output_index: 2n,
        operator: H28_A,
        active_node_link: "aa",
        scheduler_input_index: 3n,
        scheduler_redeemer_index: 4n,
        hub_oracle_ref_input_index: 5n,
      },
    },
    schema: ActiveOperatorSpendRedeemer,
  },
  {
    label: "active operator spend update defense tag3/3",
    value: {
      UpdateBondHoldNewDefense: {
        active_operator: H28_A,
        active_node_input_index: 1n,
        active_node_output_index: 2n,
      },
    },
    schema: ActiveOperatorSpendRedeemer,
  },
  {
    label: "active operator mint init tag0/1",
    value: { Init: { output_index: 1n } },
    schema: ActiveOperatorMintRedeemer,
  },
  {
    label: "active operator mint deinit tag1/0",
    value: "Deinit",
    schema: ActiveOperatorMintRedeemer,
  },
  {
    label: "active operator mint activate tag2/5",
    value: {
      ActivateOperator: {
        new_active_operator_key: H28_A,
        active_operator_anchor_element_output_index: 1n,
        active_operator_inserted_node_output_index: 2n,
        registered_operators_redeemer_index: 3n,
        active_operators_set_was_empty: false,
      },
    },
    schema: ActiveOperatorMintRedeemer,
  },
  {
    label: "active operator mint retire tag3/7",
    value: {
      RetireOperator: {
        active_operator_key: H28_A,
        hub_oracle_ref_input_index: 1n,
        active_operator_anchor_element_input_outref: OUTPUT_REFERENCE,
        active_operator_anchor_element_output_index: 2n,
        retired_operators_redeemer_index: 3n,
        penalize_for_inactivity: true,
        operator_removal_scheduler_sync: {
          ShowSchedulerIsAdvancing: {
            scheduler_input_index: 4n,
            scheduler_redeemer_index: 5n,
            removing_operators_anchor_element_key: null,
            removing_operator_is_the_last_member: false,
          },
        },
      },
    },
    schema: ActiveOperatorMintRedeemer,
  },
  {
    label: "active operator mint slash tag4/2",
    value: {
      SlashOperator: {
        slashing_arguments: SLASHING_ARGUMENTS,
        operator_removal_scheduler_sync: {
          ShowOperatorIsInactive: {
            scheduler_ref_input_index: 4n,
          },
        },
      },
    },
    schema: ActiveOperatorMintRedeemer,
  },
  {
    label: "active operator payload record/2",
    value: ACTIVE_OPERATOR_DATUM,
    schema: ActiveOperatorDatum,
  },
  {
    label: "operator persisted root envelope",
    value: {
      data: { Root: { data: emptyOperatorRootData } },
      link: null,
    },
    schema: LinkedListDatum,
  },
  {
    label: "active operator persisted node envelope",
    value: {
      data: { Node: { data: activeOperatorData } },
      link: "aa",
    },
    schema: LinkedListDatum,
  },
  {
    label: "registered operator payload record/1",
    value: REGISTERED_OPERATOR_DATUM,
    schema: RegisteredOperatorDatum,
  },
  {
    label: "registered duplicate status registered tag0/0",
    value: "DuplicateIsRegistered",
    schema: DuplicateOperatorStatus,
  },
  {
    label: "registered duplicate status active tag1/1",
    value: {
      DuplicateIsActive: {
        hub_oracle_ref_input_index: 1n,
      },
    },
    schema: DuplicateOperatorStatus,
  },
  {
    label: "registered duplicate status retired tag2/0",
    value: "DuplicateIsRetired",
    schema: DuplicateOperatorStatus,
  },
  {
    label: "registered operator mint init tag0/1",
    value: { Init: { output_index: 1n } },
    schema: RegisteredOperatorMintRedeemer,
  },
  {
    label: "registered operator mint deinit tag1/0",
    value: "Deinit",
    schema: RegisteredOperatorMintRedeemer,
  },
  {
    label: "registered operator mint register tag2/6",
    value: {
      RegisterOperator: {
        registering_operator: H28_A,
        root_output_index: 1n,
        registered_node_output_index: 2n,
        hub_oracle_ref_input_index: 3n,
        active_operators_element_ref_input_index: 4n,
        retired_operators_element_ref_input_index: 5n,
      },
    },
    schema: RegisteredOperatorMintRedeemer,
  },
  {
    label: "registered operator mint activate tag3/6",
    value: {
      ActivateOperator: {
        activating_operator: H28_A,
        anchor_element_input_outref: OUTPUT_REFERENCE,
        anchor_element_output_index: 1n,
        hub_oracle_ref_input_index: 2n,
        retired_operators_element_ref_input_index: 3n,
        active_operators_redeemer_index: 4n,
      },
    },
    schema: RegisteredOperatorMintRedeemer,
  },
  {
    label: "registered operator mint deregister tag4/3",
    value: {
      DeregisterOperator: {
        deregistering_operator: H28_A,
        anchor_element_input_outref: OUTPUT_REFERENCE,
        anchor_element_output_index: 1n,
      },
    },
    schema: RegisteredOperatorMintRedeemer,
  },
  {
    label: "registered operator mint slash duplicate tag5/6",
    value: {
      SlashDuplicateOperator: {
        duplicate_operator: H28_A,
        anchor_element_input_outref: OUTPUT_REFERENCE,
        anchor_element_output_index: 1n,
        duplicate_node_ref_input_index: 2n,
        duplicate_operator_status: {
          DuplicateIsActive: {
            hub_oracle_ref_input_index: 3n,
          },
        },
        bounty_claimant: H28_B,
      },
    },
    schema: RegisteredOperatorMintRedeemer,
  },
  {
    label: "registered operator persisted node envelope",
    value: {
      data: { Node: { data: registeredOperatorData } },
      link: null,
    },
    schema: LinkedListDatum,
  },
  {
    label: "retired operator payload record/1",
    value: RETIRED_OPERATOR_DATUM,
    schema: RetiredOperatorDatum,
  },
  {
    label: "retired operator mint init tag0/1",
    value: { Init: { output_index: 1n } },
    schema: RetiredOperatorMintRedeemer,
  },
  {
    label: "retired operator mint deinit tag1/0",
    value: "Deinit",
    schema: RetiredOperatorMintRedeemer,
  },
  {
    label: "retired operator mint retire tag2/6",
    value: {
      RetireOperator: {
        new_retired_operator_key: H28_A,
        bond_unlock_time: null,
        hub_oracle_ref_input_index: 1n,
        retired_operator_anchor_element_output_index: 2n,
        retired_operator_inserted_node_output_index: 3n,
        active_operators_redeemer_index: 4n,
      },
    },
    schema: RetiredOperatorMintRedeemer,
  },
  {
    label: "retired operator mint recover tag3/3",
    value: {
      RecoverOperatorBond: {
        retired_operator_key: H28_A,
        retired_operator_anchor_element_input_outref: OUTPUT_REFERENCE,
        retired_operator_anchor_element_output_index: 1n,
      },
    },
    schema: RetiredOperatorMintRedeemer,
  },
  {
    label: "retired operator mint slash tag4/1",
    value: {
      SlashOperator: {
        slashing_arguments: SLASHING_ARGUMENTS,
      },
    },
    schema: RetiredOperatorMintRedeemer,
  },
  {
    label: "retired operator persisted node envelope",
    value: {
      data: { Node: { data: retiredOperatorData } },
      link: null,
    },
    schema: LinkedListDatum,
  },
  {
    label: "mmr append witness record/2",
    value: MMR_APPEND_WITNESS,
    schema: MmrAppendWitnessDataSchema,
  },
  {
    label: "event block proof record/6",
    value: EVENT_BLOCK_PROOF,
    schema: EventBlockProofDataSchema,
  },
];
