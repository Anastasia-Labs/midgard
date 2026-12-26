# Devnet Acceptance

These rules apply to the devnet generators, configuration, and acceptance
harnesses under this directory, including watcher journeys and process recovery.

- Match the target Cardano network's verified consensus and protocol parameters,
  including cost models and execution limits; Preprod is the default target.
  [review]
- Document necessary local identity, genesis-start, funding, and topology
  differences. Historical test assumptions must not redefine deployment
  requirements. [review]
- Contract builds use the Plutarch `preprod-testing` deployment profile unless
  the task explicitly targets another profile. [review]
