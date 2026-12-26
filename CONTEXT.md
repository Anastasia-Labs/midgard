# Midgard

Midgard is an optimistic rollup on Cardano. This glossary pins the ubiquitous
language of its L1 dispute machinery and compact-transaction commitments.

## Language

### Deployment identity

**Deployment identity**:
The hub-oracle policy id, fixed by the one-shot output the deployment spent.
It is the deployment's only identity, on L1 and off it: it scopes the DA
network, stamps every local store, and is what a node serves to its clients.
_Avoid_: manifest ID, deployment marker

**Deployment manifest**:
The document recording a Midgard deployment's contracts, reference scripts,
protocol configuration, and deployment steps. It carries no identifier of its
own; the release key signs its content.

**DA deployment fingerprint**:
The deployment identity as carried in DA topics, protocol ids and messages.

**Finalized deployment manifest**:
A deployment manifest whose contents satisfy the deployment identity and
finalization checks, including the required completed deployment steps.
Finalization of the document does not establish current L1 availability or
release acceptance.

### Operator participation and fraud correction

**Operator identity**:
The signing identity accountable for an operator's commitments. The same
identity can participate again through a later registration after an earlier
bond has been slashed.
_Avoid_: bond identity

**Operator registration**:
An application to participate as an operator, backed by a bond. A later
registration by the same operator identity supplies a new bond.

**Operator bond**:
The collateral securing an operator's participation, which can remain at risk
after retirement. A new bond from a later registration is distinct from an
earlier slashed bond, even when both belong to the same operator identity.
_Avoid_: operator identity

**Fraud slash**:
The forfeiture of a particular operator bond to pay the protocol penalty and
prover reward for fraud. It does not permanently prohibit the operator
identity from registering again.

### Data availability bonding

**DA bond pool**:
The single collateral that backs every attestation of the DA committee as a
whole. Anyone may fund it, and no contributor holds a share or a claim on it.
_Avoid_: member bond, per-block DA bond, committee member stake

**DA bond**:
The fixed amount of pool backing an attestation needs in order to apply, and
the amount one DA slash takes. It is a unit of liability, not a UTxO.
_Avoid_: DA bond UTxO, attestation bond

**Pool backing**:
The part of the DA bond pool's value that a DA slash can take: everything
above the pool's fixed floor.
_Avoid_: pool balance

**Pool top-up**:
A permissionless addition of backing to the DA bond pool.

**Pool withdrawal**:
Governance's removal of backing from the DA bond pool, which only completes
after every challenge the pool could still owe has run out.
_Avoid_: bond reclaim, bond release

**DA backend**:
The deployment-selected data availability layer responsible for publishing block
payload envelopes before L1 block commitment and retrieving/verifying them
against the immutable commitment carried on L1. Currently either the bonded DA
committee (`committee-v1`) or native Celestia (`celestia-v1`).
_Avoid_: DA transport (that is only the wire layer), DA service

**DA verifier**:
The deployment-parameterized withdraw-zero validator invoked inside
`CommitBlockHeader` to verify that a block's upfront `da_commitment` satisfies
the deployment's DA scheme (inline committee quorum + pool backing for
`committee-v1`; structural commitment or future Blobstream/ZK proof for
`celestia-v1`).

**Attested commitment**:
The immutable DA commitment bound to a state-queue node at `CommitBlockHeader`
time. Under `committee-v1`, it is the hash of the `CommitmentV1` the DA
committee signed before commit, and an availability challenge runs against it;
under `celestia-v1`, it is the Celestia block height and share commitment.

**Availability challenge**:
A demand on L1 that the DA committee publish a block's attested data. It ends
either in a close, where the data was published, or a timeout, where the block
is removed and the pool is slashed.
_Avoid_: DA challenge (unqualified), data challenge

**Challenger bond**:
The collateral an availability challenger posts, which pays the committee's
costs of publishing the data. It is sized independently of the DA bond.

**DA slash**:
The forfeiture of up to one DA bond from the pool backing when an availability
challenge times out. It pays the protocol penalty and the challenger's reward.
Unlike a fraud slash, it holds no individual accountable: it removes no member
and bars no one.
_Avoid_: bond slash, committee slash

### Dispute access model (flat field-hash commitments)

**Field preimage**:
The canonical raw bytes of one compact-tx field; its flat blake2b-256 hash is
the field commitment.

**Chunk carriage**:
Publication of a field preimage as on-chain chunk UTxOs that dispute steps
reference. This is the certified tier; smaller preimages can use inline
redeemer or single raw-UTxO carriage. See [MidgardTx §8](docs/spec/midgard-tx.md#8-field-preimage-carriage-three-tiers).

**Validation thread**:
The chain of L1 step transactions prosecuting a single fault claim, linked by
a state token.
_Avoid_: proof session, dispute chain

**Step**:
One L1 transaction in a validation thread.

**Step envelope**:
The hard ceiling (16,384 bytes) that an entire step transaction — datums,
redeemers, and all — must fit within.

**Authenticate-once**:
The lazy per-field access rule: authenticate a field before slicing it, and
leave untouched fields unopened. Authentication is scoped to the chosen
carriage: inline and raw-UTxO consumers hash the full preimage in each consuming
transaction; certified carriage authenticates selected chunks against the
mint-verified manifest. A thread checkpoint does not by itself replace these
checks. See [MidgardTx §7](docs/spec/midgard-tx.md#7-access-invariants-normative-for-every-consumer).

**Offset-and-slice access**:
Reading an item by slicing authenticated carriage bytes at a known offset.

**Fixed-stride field**:
A field whose items share one exact width, making every item offset
arithmetic: spend inputs, reference inputs, observers, signers, and address
witnesses.

**Boundary discovery**:
The header walk that locates item boundaries in a variable-width field. Paid
per access by the step that needs it; never persisted (no offset table).

**Resumable walk checkpoint**:
The small thread-state record — field, byte offset, item index — that carries
a paused walk across steps. Its validity is lineage-vouched: each step
verifies the segment it walked before writing the next checkpoint.

**Positions-not-bytes**:
The thread-state invariant: the continuing datum may carry offsets, indices,
fixed-width scalars, and 32-byte digests — never verbatim preimage content.

**Per-asset conservation fault**:
The fault statement "this transaction fails value conservation for asset A",
with the prover naming A. Its accumulator is a single integer; its truth
implies general non-conservation.
_Avoid_: whole-Value conservation proof

**Witness-minimal fault statement**:
The principle that every fault family is stated as the smallest existential
claim implying the block-level fault, with the prover naming the witness —
the asset, the item index, the byte position.

**Value bookmark**:
The fixed scalar record — byte offset, policies remaining, assets remaining,
running sum — that carries a paused intra-Value walk across steps. Values
have fixed grammar depth, so no stack is ever needed.

**Canonical-Data Acceptor (CDA)**:
The byte-level canonicity and interior-access routines for serialized Plutus
Data (`Midgard.Lib.CanonicalPlutusData` and `Midgard.Lib.Cbor.Deserialise`).
Distinguishes canonical `serialiseData` bytes from non-canonical CBOR forms
that a permissive decoder can still materialize, supports canonical tag-2/3
bignums and tag-102 constructors, and carries a hash-chained streaming frame
stack (`pstackRoot` / `prunV1`) across multi-step scans.
See [MidgardTx §11.2](docs/spec/midgard-tx.md#112-the-canonical-data-acceptor-case-b).
_Avoid_: full on-chain decode, datum Merkleization

### Fault-proof workflow assembly

**Family application registry**:
The single frozen table, keyed by catalogue category, that says how each
fault-proof family is applied to a deployment: one family record for every
catalogue category, so its key set is the installed set and the watcher
derives its installed and missing category lists from it. It states a
family's reference-script roster, its required parts and its construction
once, so that readiness, configuration and the derived runner table are
driven from one place rather than from parallel per-family branches.
_Avoid_: family table, workflow registry (that is the adapter registration set)

**Family record**:
One row of the family application registry: the category, the roster of role
to deployment-manifest contract name, the optional parts the family requires
(replay context),
the callbacks that bind its config, construct its workflow and execute it,
and whether the constructed workflow must carry the invocation's decision
digest. Applying a record refuses when a required part is missing. Linear rows are derived from the
family definition and the linear family spec; a family that is not derivable
is hand-written with explicit type arguments.
_Avoid_: family entry, registry record (unqualified)

**Family definition**:
The frozen, per-category record from which a fault-proof family's
manifest-bound workflow is assembled: step datum schemas, witness roles,
replayer, adapter arm, and the prerequisites the family declares (field
carriage, proof chunks). It is separate from the family's spec. A linear
arm takes its step contract names and chain shape from the linear family
spec and never re-declares them; a cursor arm carries the cursor spec, which
fixes only the chain topology, together with the step contract names, the
action refiner and the cursor transaction port.
_Avoid_: family config, workflow definition, spec (for the definition)

**Manifest-bound family assembly**:
The single module that turns a family definition and a deployment-bound
config into a runnable workflow in one fixed order: bind the verified
manifest, check the signer, bind every reference script, start the L1
observation port, build the transaction port and adapter, apply the declared
prerequisites (field carriage before proof chunks), then hand the result to
the retained-DA runner. Per-family constructors are aliases over it.
_Avoid_: per-family workflow constructor (as the primary term)
