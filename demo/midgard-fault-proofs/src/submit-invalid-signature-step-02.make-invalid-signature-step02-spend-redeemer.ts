import {
  requireInputIndex,
  requireMintRedeemerIndex,
  requireOwnSpendPurpose,
  requireUniqueOutputIndex,
} from "@al-ft/midgard-sdk/core";
import {
  type FieldOpening,
  InvalidSignatureStep02Datum,
  InvalidSignatureStep02SpendRedeemer,
} from "@al-ft/midgard-sdk/fraud-proof";
import {
  type BuildTxWithRedeemer,
  Data,
  type RedeemerContext,
  type UTxO,
} from "@lucid-evolution/lucid";

import { outRefLabel, type ResolvedProverSigner } from "./runtime.js";
import { outputWithDatumAndUnitPredicate } from "./tx-layout.js";
import { type LocallyEvaluatedTransaction } from "./workflow/transaction-boundary.js";

export type InvalidSignatureStep02Build = {
  readonly transaction: LocallyEvaluatedTransaction;
  readonly walletSource: string;
  readonly proverAddress: string;
  readonly fraudProver: string;
  readonly threadOutRef: string;
  readonly fraudProofOutRef: string;
  readonly fraudulentHeaderHash: string;
  readonly computationThreadPolicyId: string;
  readonly computationThreadAssetName: string;
  readonly computationThreadUnit: string;
  readonly fraudProofPolicyId: string;
  readonly fraudProofAssetName: string;
  readonly fraudProofUnit: string;
  readonly fraudProofAddress: string;
  readonly secondStepAddress: string;
  readonly badTxId: string;
  /** §4's flat commitment for field 7 — re-derived here and by the door. */
  readonly badAddrTxWitsHash: string;
  /** The witness-set half of `WitnessAnchor`, as the thread carried it. */
  readonly badTxWitnessSetHash: string;
  readonly addrTxWitsPreimageItemCount: number;
  readonly badAddrTxWitIndex: number;
  readonly badAddrTxWitVerificationKey: string | null;
  readonly inputIndex: number;
  readonly outputIndex: number;
  readonly computationThreadMintRedeemerIndex: number;
  readonly fraudProofMintRedeemerIndex: number;
};

type InvalidSignatureStep02DatumWithState = InvalidSignatureStep02Datum & {
  readonly data: NonNullable<InvalidSignatureStep02Datum["data"]>;
};

export type InvalidSignatureStep02ResolvedLayout = {
  readonly inputIndex: bigint;
  readonly outputIndex: bigint;
  readonly computationThreadMintRedeemerIndex: bigint;
  readonly fraudProofMintRedeemerIndex: bigint;
};

export type InvalidSignatureStep02SpendLayout = Omit<
  InvalidSignatureStep02ResolvedLayout,
  "computationThreadMintRedeemerIndex"
>;

export const requireStep02Datum = ({
  threadUtxo,
  signer,
}: {
  readonly threadUtxo: UTxO;
  readonly signer: ResolvedProverSigner;
}): InvalidSignatureStep02DatumWithState => {
  if (threadUtxo.datum == null) {
    throw new Error(`Thread UTxO ${outRefLabel(threadUtxo)} is missing datum.`);
  }
  const datum = Data.from(threadUtxo.datum, InvalidSignatureStep02Datum);
  if (datum.fraud_prover !== signer.paymentKeyHash) {
    throw new Error(
      `Thread UTxO fraud_prover ${datum.fraud_prover} does not match prover signer ${signer.paymentKeyHash}.`,
    );
  }
  if (datum.data === null) {
    throw new Error(
      "Invalid-signature step 02 input datum must carry the bad transaction id and its address-witness collection hash.",
    );
  }
  return datum as InvalidSignatureStep02DatumWithState;
};

export const makeInvalidSignatureStep02SpendRedeemer = ({
  threadUtxo,
  fraudProofAddress,
  fraudProofPolicyId,
  fraudProofUnit,
  fraudProofDatum,
  addrTxWitsOpeningFor,
  badAddrTxWitIndex,
  onLayout,
}: {
  readonly threadUtxo: UTxO;
  readonly fraudProofAddress: string;
  readonly fraudProofPolicyId: string;
  readonly fraudProofUnit: string;
  readonly fraudProofDatum: string;
  /** Resolves the opening's carriage against the built reference inputs. */
  readonly addrTxWitsOpeningFor: (ctx: RedeemerContext) => FieldOpening;
  readonly badAddrTxWitIndex: bigint;
  readonly onLayout: (layout: InvalidSignatureStep02SpendLayout) => void;
}): BuildTxWithRedeemer =>
  ((ctx) => {
    requireOwnSpendPurpose(ctx, threadUtxo, "invalid-signature step 02");
    const layout: InvalidSignatureStep02SpendLayout = {
      inputIndex: requireInputIndex(
        ctx,
        threadUtxo,
        "invalid-signature step 02",
      ),
      outputIndex: requireUniqueOutputIndex(
        ctx.outputs,
        outputWithDatumAndUnitPredicate({
          address: fraudProofAddress,
          datum: fraudProofDatum,
          unit: fraudProofUnit,
        }),
        "invalid-signature step 02 fraud-proof",
      ),
      fraudProofMintRedeemerIndex: requireMintRedeemerIndex(
        ctx,
        fraudProofPolicyId,
        "invalid-signature step 02 fraud-proof",
      ),
    };
    onLayout(layout);
    return Data.to(
      {
        Continue: [
          {
            input_index: layout.inputIndex,
            output_index: layout.outputIndex,
            fraud_proof_mint_redeemer_index: layout.fraudProofMintRedeemerIndex,
            addr_tx_wits_opening: addrTxWitsOpeningFor(ctx),
            bad_addr_tx_wit_index: badAddrTxWitIndex,
          },
        ],
      },
      InvalidSignatureStep02SpendRedeemer,
    );
  }) satisfies BuildTxWithRedeemer;
