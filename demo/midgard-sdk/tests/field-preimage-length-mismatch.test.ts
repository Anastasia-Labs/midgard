import { Data } from "@lucid-evolution/lucid";
import { describe, expect, it } from "vitest";

import {
  FieldPreimageLengthState,
  FieldPreimageLengthStep01RedeemerSchema,
  FieldPreimageLengthStep02RedeemerSchema,
  FieldPreimageLengthStep02StateSchema,
  FieldPreimageLengthStep03RedeemerSchema,
} from "../src/fraud-proof/field-preimage-length-mismatch.js";
import { acceptedVerdictSubject } from "../src/fraud-proof/proof-thread-substrate.js";

const TX_ID = "11".repeat(32);
describe("fieldPreimageLengthMismatch V1", () => {
  it("has a stable state encoding golden", () => {
    expect(
      Data.to(
        {
          subject: acceptedVerdictSubject(TX_ID),
          field_index: 2n,
          declared_length: 2n,
          actual_length: 1n,
        },
        FieldPreimageLengthState,
      ),
    ).toBe(`d8799fd8799f0100005820${TX_ID}40d87a80ff020201ff`);
  });

  it("pins the four-script dispatch, authentication, and terminal ABI", () => {
    const dispatch = {
      Continue: [
        {
          RecordForced: { input_index: 0n, output_index: 1n },
        },
      ],
    };
    const pending = "PendingForced";
    const authenticate = {
      Continue: [
        {
          AuthenticateAccepted: {
            input_index: 0n,
            output_index: 1n,
            claim: {
              BodyFieldClaim: {
                field_index: 2n,
                carriage: { Inline: { preimage: "80" } },
              },
            },
          },
        },
      ],
    };
    const terminal = {
      Continue: [
        {
          input_index: 0n,
          output_index: 0n,
          fraud_proof_mint_redeemer_index: 0n,
        },
      ],
    };
    expect(
      Data.to(dispatch as never, FieldPreimageLengthStep01RedeemerSchema),
    ).toBe("d87a9fd87a9f0001ffff");
    expect(
      Data.to(pending as never, FieldPreimageLengthStep02StateSchema),
    ).toBe("d87a80");
    expect(
      Data.to(authenticate as never, FieldPreimageLengthStep02RedeemerSchema),
    ).toBe("d87a9fd8799f0001d8799f02d8799f4180ffffffff");
    expect(
      Data.to(terminal as never, FieldPreimageLengthStep03RedeemerSchema),
    ).toBe("d87a9fd8799f000000ffff");
  });
});
