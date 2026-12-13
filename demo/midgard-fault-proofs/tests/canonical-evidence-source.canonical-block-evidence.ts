import { decodeMidgardFieldPreimage } from "@al-ft/midgard-core";
import { daBlobId, splitDaBlockBytes } from "@al-ft/midgard-core/da-blob";
import { encodeDaBlockManifest } from "@al-ft/midgard-core/da-messages";
import {
  computeDaSha256Hash,
  DaRequestResponseProtocol,
} from "@al-ft/midgard-core/da-transport";
import { encodeHeaderCbor } from "@al-ft/midgard-sdk/core";
import * as SDK from "@al-ft/midgard-sdk/fraud-proof";
import { daBlockEnvelope } from "@al-ft/midgard-sdk/test-support/da-block-bytes";
import { describe, expect, it } from "vitest";

import {
  authenticateTransactionsInclusionRoots,
  canonicalBlockEvidenceFromVerifiedPayload,
  fetchCanonicalBlockEvidence,
} from "../src/evidence/canonical-block-evidence.js";
import { fetchClassificationEvidence } from "../src/evidence/fraud-proof-evidence.js";
import {
  findMintItemNonCanonicalEvidence,
  transactionHasNonCanonicalMintItem,
} from "../src/mint-item-non-canonical/replay.js";
import { retainedPayloadReplaySource } from "../src/retained-payload-replay-source.js";
import type { RetainedDaLibp2pTransport } from "../src/transition-trace/fetch.admit-retained-da-provenance.js";
import { DaBlobRetainedDaSource } from "../src/transition-trace/fetch.da-blob-retained-da-source.js";
import { fetchRetainedDaPayloadByHeaderHash } from "../src/transition-trace/fetch.retained-block.js";
import {
  DA_PROVENANCE,
  doubleSpendBlock,
  evidenceFor,
  rejectionCode,
  StubDaSource,
  validBlock,
} from "./canonical-evidence-source.provenance-admission.js";
import {
  authenticatedHeaderObservation,
  h28,
  h32,
} from "./helpers/canonical-block-evidence-fixture.js";

describe("canonical block evidence", () => {
  it("binds public DA payload bytes to the authenticated L1 header", async () => {
    const fixture = await doubleSpendBlock();
    const evidence = await evidenceFor(fixture);

    expect(evidence.grade).toBe("security");
    expect(evidence.headerHash).toBe(fixture.headerHash);
    expect(evidence.payloadEnvelopeSha256).toBe(
      computeDaSha256Hash(fixture.payloadEnvelopeCbor).toString("hex"),
    );
    expect(evidence.transactions.map((tx) => tx.nodeTxId).sort()).toEqual(
      fixture.transactions.map((tx) => tx.txId).sort(),
    );
    // Every transaction byte is the payload's authenticated canonical preimage.
    for (const tx of evidence.transactions) {
      const expected = fixture.transactions.find(
        (candidate) => candidate.txId === tx.nodeTxId,
      );
      expect(tx.txCbor).toBe(expected?.canonicalCbor.toString("hex"));
    }
  });

  it("never reuses transaction fields after raw bytes or their hex payload change", async () => {
    const block = await evidenceFor(await validBlock());
    const transaction = block.transactions[0]!;
    const bytes = block.reconstruction.transactions[0]!.fullTransactionCbor;
    expect(findMintItemNonCanonicalEvidence([transaction])).toEqual([]);
    expect(transactionHasNonCanonicalMintItem(bytes)).toBe(false);

    bytes.fill(0);
    expect(() => transactionHasNonCanonicalMintItem(bytes)).toThrow();
    expect(findMintItemNonCanonicalEvidence([transaction])).toEqual([]);

    Object.assign(transaction, { txCbor: block.transactions[1]!.txCbor });
    expect(() => findMintItemNonCanonicalEvidence([transaction])).toThrow(
      "mintItemNonCanonical replay transaction identity changed",
    );
  });

  it("opens the canonical fields once only for the exact row of this classification", async () => {
    const fixture = await validBlock();
    const { sources } = retainedPayloadReplaySource({
      sources: [new StubDaSource("public", fixture.payloadEnvelopeCbor)],
    });
    const open = () =>
      fetchClassificationEvidence({
        observation: authenticatedHeaderObservation(fixture),
        sources,
      });
    const first = await open();
    const second = await open();
    if (
      first.routed.kind !== "canonical_block" ||
      second.routed.kind !== "canonical_block"
    )
      throw new Error("Expected a canonical block");
    const entries = first.routed.evidence.reconstruction.transactions;
    const standalone = (await evidenceFor(fixture)).reconstruction;
    expect(first.routed.evidence.reconstruction.rootData.transactions).toEqual(
      standalone.rootData.transactions,
    );
    expect(entries).toEqual(standalone.transactions);
    const tx = entries[0]!;
    expect(second.takeTransactionFields(tx)).toBeUndefined();
    expect(first.takeTransactionFields({ ...tx })).toBeUndefined();
    const fields = first.takeTransactionFields(tx);
    expect(fields?.spends).toEqual(
      decodeMidgardFieldPreimage(tx.spendInputsPreimage),
    );
    expect(fields?.created).toEqual(
      decodeMidgardFieldPreimage(tx.outputsPreimage),
    );
    expect(first.takeTransactionFields(tx)).toBeUndefined();
    entries[1]!.fullTransactionCbor.fill(0);
    expect(first.takeTransactionFields(entries[1]!)).toBeUndefined();
    const other = second.routed.evidence.reconstruction.transactions[0]!;
    other.valueBytes.fill(0);
    expect(second.takeTransactionFields(other)).toBeUndefined();
  });

  it("owns the offline bytes while admitting an observation", async () => {
    const fixture = await validBlock();
    const bytes = Buffer.from(fixture.payloadEnvelopeCbor);
    const pending = canonicalBlockEvidenceFromVerifiedPayload({
      observation: authenticatedHeaderObservation(fixture),
      payloadEnvelopeCbor: bytes,
      daProvenance: DA_PROVENANCE,
    });
    bytes.fill(0);
    expect((await pending).reconstruction.payloadEnvelopeCbor).toEqual(
      fixture.payloadEnvelopeCbor,
    );
  });

  it("fetches evidence over the public retained-DA source with peer fallback", async () => {
    const fixture = await doubleSpendBlock();
    const evidence = await fetchCanonicalBlockEvidence({
      observation: authenticatedHeaderObservation(fixture),
      sources: [
        new StubDaSource("dead-peer"),
        new StubDaSource("live-peer", fixture.payloadEnvelopeCbor),
      ],
      retries: 0,
    });
    expect(evidence.provenance.da.trustClass).toBe(
      "public_or_permissionless_da",
    );
    expect(evidence.provenance.da.sourceId).toBe("live-peer/peer-a");
    expect(evidence.transactions).toHaveLength(3);
  });

  it("admits a manifest and verified blobs at the public-DA boundary", async () => {
    const fixture = await doubleSpendBlock();
    const blobs = splitDaBlockBytes(fixture.payloadEnvelopeCbor);
    const transport: RetainedDaLibp2pTransport = {
      request: async ({ protocol, payload }) => {
        if (protocol === DaRequestResponseProtocol.manifestByHeader) {
          expect(payload.toString("hex")).toBe(fixture.headerHash);
          return encodeDaBlockManifest({
            deploymentFingerprint: Buffer.from(h28(0x99), "hex"),
            header: encodeHeaderCbor(fixture.header),
            blobs: blobs.map((blob) => ({
              blobId: daBlobId(blob),
              byteLength: blob.byteLength,
            })),
          });
        }
        return (
          blobs.find((blob) => daBlobId(blob).equals(payload)) ??
          Buffer.alloc(0)
        );
      },
    };
    const source = new DaBlobRetainedDaSource({
      sourceId: "public-da",
      deploymentFingerprint: h28(0x99),
      peers: [{ peerId: "peer-a" }],
      transport,
    });
    const payload = await fetchRetainedDaPayloadByHeaderHash({
      headerHash: fixture.headerHash,
      sources: [source],
      retries: 0,
    });
    expect(payload.payloadEnvelopeCbor).toEqual(fixture.payloadEnvelopeCbor);
    expect(payload.provenance).toMatchObject({
      trustClass: "public_or_permissionless_da",
      sourceId: "public-da/peer-a",
      grade: "security",
    });
    expect(() =>
      SDK.assertSecurityGradeEvidence(payload.provenance),
    ).not.toThrow();
  });

  it("rejects DA bytes served for a different block", async () => {
    const fixture = await doubleSpendBlock();
    const other = await validBlock();
    await expect(
      canonicalBlockEvidenceFromVerifiedPayload({
        observation: authenticatedHeaderObservation(fixture),
        payloadEnvelopeCbor: other.payloadEnvelopeCbor,
        daProvenance: DA_PROVENANCE,
      }),
    ).rejects.toThrowError(/header/iu);
  });

  it("rejects a mutated payload whose roots no longer match the committed header", async () => {
    const fixture = await doubleSpendBlock();
    // Drop one committed transaction: roots and counts must both fail.
    const mutated = await daBlockEnvelope({
      ...fixture.block,
      transactions: fixture.block.transactions?.slice(1),
    });
    await expect(
      canonicalBlockEvidenceFromVerifiedPayload({
        observation: authenticatedHeaderObservation(fixture),
        payloadEnvelopeCbor: mutated,
        daProvenance: DA_PROVENANCE,
      }),
    ).rejects.toThrowError();
  });

  it("rejects a DA record that claims an operator-private origin", async () => {
    const fixture = await doubleSpendBlock();
    expect(
      await rejectionCode(async () =>
        canonicalBlockEvidenceFromVerifiedPayload({
          observation: authenticatedHeaderObservation(fixture),
          payloadEnvelopeCbor: fixture.payloadEnvelopeCbor,
          daProvenance: {
            trustClass: "operator_private_database",
            sourceId: "node-db",
            grade: "security",
          },
        }),
      ),
    ).toBe("prohibited_trust_class");
  });

  it("rejects a security-grade record from a non-DA public class", async () => {
    const fixture = await doubleSpendBlock();
    expect(
      await rejectionCode(async () =>
        canonicalBlockEvidenceFromVerifiedPayload({
          observation: authenticatedHeaderObservation(fixture),
          payloadEnvelopeCbor: fixture.payloadEnvelopeCbor,
          daProvenance: {
            trustClass: "deterministic_local_computation",
            sourceId: "local",
            grade: "security",
          },
        }),
      ),
    ).toBe("da_evidence_wrong_trust_class");
  });
});

describe("transactions-root inclusion authentication", () => {
  it("authenticates the exact transaction-source convention", async () => {
    const fixture = await doubleSpendBlock();
    const evidence = await evidenceFor(fixture);
    const authentication = evidence.inclusionRootAuthentication;

    expect(authentication.sourceInclusionAuthenticated).toBe(true);
    expect(authentication.sourceValueCountedRoot).toBe(
      fixture.header.transactionsRoot,
    );
    expect(authentication.sourceValueCount).toBe(3n);
    expect(authentication.l2TransactionCount).toBe(3n);
  });

  it("is recomputed from evidence, not trusted from the caller", async () => {
    const fixture = await doubleSpendBlock();
    const evidence = await evidenceFor(fixture);
    const recomputed = await authenticateTransactionsInclusionRoots({
      header: fixture.header,
      reconstruction: evidence.reconstruction,
      transactions: evidence.transactions,
    });
    expect(recomputed).toEqual(evidence.inclusionRootAuthentication);
  });

  it("accepts a source-value root that re-commits to the header", () => {
    const authenticated: SDK.TransactionsInclusionRootAuthentication = {
      headerTransactionsRoot: h32(0xab),
      l2TransactionCount: 2n,
      sourceValuePhasRoot: h32(0xcd),
      sourceValueCountedRoot: h32(0xab),
      sourceValueCount: 2n,
      sourceInclusionAuthenticated: true,
    };
    expect(
      SDK.assertTransactionSourceInclusionRootAuthenticated(authenticated),
    ).toEqual(authenticated);
  });
});
