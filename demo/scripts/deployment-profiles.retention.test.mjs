import assert from "node:assert/strict";
import { test } from "node:test";

import {
  profileDigest,
  readProfiles,
  validateProfile,
} from "./deployment-profiles.mjs";

const profiles = readProfiles();
for (const name of ["preprod-public", "preprod-rehearsal"]) {
  const profile = profiles[name];

  test(`${name} binds 120 days of DA retention into the deployment identity`, () => {
    assert.equal(profile.da_transport.retention_days, 120);
    const retentionMs = profile.da_transport.retention_days * 86_400_000;
    assert.ok(retentionMs > profile.timing.da_bond_withdraw_delay_ms);
    assert.ok(retentionMs > 1.5 * profile.timing.block_maturity_ms);
    const previous = structuredClone(profile);
    previous.da_transport.retention_days = 15;
    validateProfile(previous, name);
    assert.notEqual(profileDigest(profile), profileDigest(previous));
  });

  test(`${name} refuses DA retention below the transport floor or malformed values`, () => {
    for (const days of [0, 14, 15.5, "15", Number.MAX_SAFE_INTEGER]) {
      const changed = structuredClone(profile);
      changed.da_transport = { retention_days: days };
      assert.throws(() => validateProfile(changed, name), /retention_days/u);
    }
    const extra = structuredClone(profile);
    extra.da_transport.compatibility = true;
    assert.throws(() => validateProfile(extra, name), /da_transport/u);
  });
}
