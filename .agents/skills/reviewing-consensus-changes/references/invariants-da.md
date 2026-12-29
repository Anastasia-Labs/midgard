# Data-availability invariants

Modules are under `onchain/plutarch/src/Midgard/Validators/`. Decisions: the
[bond pool](../../../../docs/midgard/decisions/da-committee-bond-pool.md) and the
[DA backend](../../../../docs/midgard/decisions/modular-da-backend.md).

- **DA1. A threshold is between two thirds of its set, rounded up, and the whole
  set**, at mint and in every later datum. A test of the helper does not show that
  the handler calls it. `DaParamsGovernor.hs`
- **DA2. A commit carries enough current committee signatures**: sorted, distinct,
  over the header hash and commitment, under the governed parameters it references.
  `DaVerifier.hs`
- **DA3. A block commits only while the pool holds one full bond** above its floor and
  is not withdrawing. `DaVerifier.hs`
- **DA4. A block's `da_commitment` never changes.** Opening, closing and timing out a
  challenge each present its preimage, and only the challenge status changes. The
  node keeps its NFT, address, link, header, `block_time` and fraud marker, and has no
  reference script. Its lovelace may grow. `StateQueue.hs`,
  `AvailabilityChallengeYields/`
- **DA5. A challenge record is real only at the availability address with its token
  and exact value.** It opens strictly before the challenge window ends.
  `AvailabilityChallengeYields/`, `CorrectionLock.hs`
- **DA6. Each challenge step pays a positive fee within its cap.** At timeout the cap
  covers only the challenger's share; the penalty comes on top.
  `AvailabilityChallengeYields/`
- **DA7. A lost challenge takes up to one bond from the pool, in the timeout
  transaction.** The pool is always spent, even when empty or withdrawing. The penalty
  is filled first and burned as fee. One output pays the challenger the rest together
  with their own refund. The pool keeps its address and datum.
  `AvailabilityChallengeYields/Timeout.hs`, `DaBondPool.hs`
- **DA8. One withholding episode costs one bond.** Blocks queued behind the withheld
  one are removed without another slash. Accepting a pool below one bond at commit, or
  slashing again while the lock is held, breaks this. `StateQueueYields/Remove.hs`,
  `DaBondPool.hs`
- **DA9. The pool's slash arm trusts the shape of the other challenge arms.** It never
  reads the challenge redeemer. It relies on Close counting its inputs and outputs
  exactly, so relaxing or batching Close opens a drain. `DaBondPool.hs`,
  `AvailabilityChallengeYields/Close.hs`
- **DA10. A timeout changes no operator directory.** Those changes go in separate
  transactions. `AvailabilityChallengeYields/Timeout.hs`
