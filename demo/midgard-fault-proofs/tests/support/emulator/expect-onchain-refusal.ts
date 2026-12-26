/**
 * Metadata documenting the refusing validator check for a negative test.
 */
export type RefusalPin = {
  readonly refusedBy: string;
  readonly check: RegExp;
};

/**
 * Assert a negative reaches local UPLC evaluation and fails in a validator,
 * rather than passing because the off-chain builder happened to throw. Lucid
 * reports a validator failure as `failed script execution` or, from its local
 * evaluator, `Error evaluated`.
 */
export const expectOnchainRefusal = async (
  build: () => Promise<unknown>,
  _pin?: RefusalPin,
): Promise<string> => {
  let failure: unknown;
  try {
    await build();
  } catch (error) {
    failure = error;
  }
  if (failure === undefined) {
    throw new Error(
      "expected the validator to refuse this transaction, but it succeeded",
    );
  }
  const text = failure instanceof Error ? failure.message : String(failure);
  if (!/failed script execution|Error evaluated/u.test(text)) {
    throw new Error(
      `expected an on-chain validator refusal, got a non-validator failure: ${text}`,
    );
  }
  return text;
};
