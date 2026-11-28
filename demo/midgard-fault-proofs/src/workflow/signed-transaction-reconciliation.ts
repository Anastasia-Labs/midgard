export type SignedWorkflowTransaction = Readonly<{
  transactionHash: string;
  signedTransactionCborHex: string;
}>;
