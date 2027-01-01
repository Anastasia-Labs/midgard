import { type FraudProofRawL1Snapshot } from "../../src/workflow/index.js";
import { fixture } from "./raw-l1-terminal-fixture.fixture.js";
import { genesisRootUtxo, hash32 } from "./raw-l1-terminal-fixture.output.js";

/** Canonical fixture rewind retaining the authenticated header/proof mints. */
export const rollBackTerminalFixture = ({
  snapshot,
  definition,
}: Awaited<ReturnType<typeof fixture>>): FraudProofRawL1Snapshot => {
  const removal = snapshot.transactions[0]!;
  const [target, bond] = removal.resolvedInputs;
  if (target === undefined || bond === undefined)
    throw new Error("fixture requires its exact removal inputs");
  const root = genesisRootUtxo(definition, `${hash32("63")}#0`);
  return {
    ...snapshot,
    transactions: snapshot.transactions.filter(
      ({ txHash }) => txHash !== removal.txHash,
    ),
    history: snapshot.history.map((entry) => ({
      ...entry,
      transactionHashes: entry.transactionHashes.filter(
        (txHash) => txHash !== removal.txHash,
      ),
    })),
    scopes: snapshot.scopes.map((scope) =>
      scope.role === "state_queue"
        ? { ...scope, utxos: [root, target] }
        : scope.role === "active_operator_directory"
          ? { ...scope, utxos: [bond] }
          : scope,
    ),
  };
};
