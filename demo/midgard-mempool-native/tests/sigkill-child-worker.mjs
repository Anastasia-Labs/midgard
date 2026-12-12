import { writeSync } from "node:fs";

import { CausalMempool } from "../dist/index.js";

const [, , walDir, laneCountArg, roundIndexArg] = process.argv;
if (!walDir) {
  throw new Error(
    "Usage: sigkill-child-worker.mjs <walDir> <laneCount> <roundIndex>",
  );
}

const laneCount = Number(laneCountArg ?? "16");
const roundIndex = Number(roundIndexArg ?? "1");

const makeTxId = (seed) => {
  const buf = new Uint8Array(32);
  const view = new DataView(buf.buffer);
  view.setBigUint64(0, BigInt(seed), true);
  view.setBigUint64(
    8,
    (BigInt(seed) * 0x9e3779b97f4a7c15n) & 0xffffffffffffffffn,
    true,
  );
  view.setBigUint64(16, BigInt(seed) ^ 0xa5a55a5a12345678n, true);
  view.setBigUint64(24, BigInt(roundIndex), true);
  return buf;
};

const makeOutref = (txSeed, index) => {
  const buf = new Uint8Array(36);
  buf.set(makeTxId(txSeed), 0);
  new DataView(buf.buffer).setUint32(32, index, true);
  return buf;
};

const makeOutput = (seed) => {
  const buf = new Uint8Array(48);
  buf.fill(0xa1);
  new DataView(buf.buffer).setBigUint64(0, BigInt(seed), true);
  return buf;
};

const pool = CausalMempool.open({
  walDir,
  segmentMaxBytes: 256n * 1024n,
  groupCommitWindowUs: 2_500,
  syncMode: "fdatasync",
});

// Signal parent that recovery/open succeeded.
writeSync(1, `READY ${pool.openSummary.recoveredTxCount.toString()}\n`);

const runLane = async (laneId) => {
  const baseSeed = roundIndex * 10_000_000 + (laneId + 1) * 100_000;
  let prevOutref = makeOutref(baseSeed, 0);
  let prevSeq = 0n;
  let depth = 0;

  for (;;) {
    const batchSize = 4;
    const batch = [];
    const txIdsHex = [];
    const expectedParentOffset = [];
    for (let i = 0; i < batchSize; i += 1) {
      depth += 1;
      const seed = baseSeed + depth;
      const txId = makeTxId(seed);
      const cbor = new Uint8Array(240);
      cbor.fill(0x84);
      new DataView(cbor.buffer).setBigUint64(0, BigInt(seed), true);
      const producedOutref = makeOutref(seed, 0);
      batch.push({
        submitSource: "native",
        fee: BigInt(100 + depth),
        exUnitsMem: 0n,
        exUnitsSteps: 0n,
        txId,
        txCbor: cbor,
        spentOutrefs: [prevOutref],
        producedOutputs: [{ outref: producedOutref, output: makeOutput(seed) }],
      });
      txIdsHex.push(Buffer.from(txId).toString("hex"));
      expectedParentOffset.push(i === 0 ? prevSeq : -1n);
      prevOutref = producedOutref;
    }

    const res = await pool.admitBatch(batch, { allOrNothing: true });
    if (res.acceptedCount !== batchSize) {
      throw new Error(
        `Lane ${laneId} unexpected rejection: ${JSON.stringify(res.results)}`,
      );
    }

    // Write each acknowledged tx line synchronously AFTER fdatasync resolved.
    // Each line is ~100 bytes (<< POSIX PIPE_BUF 4096) so writes are atomic.
    let lineParent = prevSeq;
    for (let i = 0; i < batchSize; i += 1) {
      const seq = res.results[i].acceptSeq;
      const parentSeq = i === 0 ? lineParent : res.results[i - 1].acceptSeq;
      const line = `ACK ${seq.toString()} ${txIdsHex[i]} ${parentSeq.toString()} ${laneId} ${depth - batchSize + i + 1};\n`;
      writeSync(1, line);
      lineParent = seq;
    }
    prevSeq = res.lastAcceptSeq;
  }
};

await Promise.all(Array.from({ length: laneCount }, (_, id) => runLane(id)));
