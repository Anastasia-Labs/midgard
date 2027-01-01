# Always-succeeds emulator fixture

Status: Active

Last reviewed: 2026-12-22.

This static PlutusV3 blueprint supplies the permissive script fixture used by
SDK and node emulator scenarios. It is not a Midgard protocol validator or a
deployment security check. The scenario under test must supply the actual
protocol scripts.

The primary protocol blueprint is generated separately under `onchain/plutarch`.
