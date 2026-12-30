# Withdraw-zero yielding

A spending validator can delegate the work of one redeemer arm to a rewarding validator
in the same transaction. Midgard calls this **yielding**. It keeps each script small
enough to publish and adds no transaction.

```text
one transaction
  ├─ spends the thread UTxO       → generic spending validator
  └─ withdraws zero from Script H → arm-specific rewarding validator
```

There is no call or return value: the transaction is valid only when both scripts are.

## The handshake

The spending arm must do every step. If one is missing, the delegate can be any script.

1. Resolve `reference_inputs[yield_to_ref_input_index]`; an index out of range fails.
2. Require the exact deployment NFT for this arm in that output: policy, name, quantity 1.
   A target that is valid for another arm must not pass.
3. Read `H` from the output's `reference_script`, which must be present.
4. Require a withdrawal from `Script(H)` of exactly zero.
5. When the delegation carries a claim, read the redeemer of the exact purpose
   `Withdraw(Script(H))` and bind it to this arm's input, output, state and action. The
   ledger already allows only one redeemer per purpose. Other withdrawals may be present,
   so look it up by purpose.

The rewarding validator then checks the transition in the same transaction.

- If the transaction can spend more than one compatible thread, either the rewarding
  validator covers all of them or the spending side allows only one. One withdrawal must
  not discharge two spends.
- Input and output datum shapes are still checked by one of the two sides.

## Deployment

Publish the rewarding validator as a reference script in the output that holds its NFT,
register `Script(H)` as a reward account before anything yields to it, and record both in
the deployment manifest. If the output or the registration is missing, no valid
transaction can be built, which is a liveness failure.

## In this repository

- `onchain/plutarch/src/Midgard/Lib/Context.hs`: redeemer lookup, and the delegated
  `phas` and `pexcludes` helpers. These bind to a script hash fixed at deployment instead
  of doing the NFT steps.
- `onchain/plutarch/src/Midgard/Lib/Mpf/Chunked.hs`: takes a verifier hash that its caller
  has already authenticated, so review the caller.
- `demo/mg-sequencer/src/transactions/initialization.ts`: reward account registration.
