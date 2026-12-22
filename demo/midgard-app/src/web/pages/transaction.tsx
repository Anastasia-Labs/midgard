import { useQueries, useQuery } from "@tanstack/react-query";
import { type ReactNode } from "react";

import {
  type DecodedTransaction,
  type OutputReference,
  type Token,
  type TransactionOutput,
} from "../chain/decode.js";
import { Stages } from "../components/stages.js";
import {
  Ada,
  Code,
  Empty,
  Level,
  LEVELS,
  LoadError,
  PageTitle,
  Skeleton,
  TimeAgo,
} from "../components/ui.js";
import { formatTime, shorten } from "../format.js";
import { loadChain } from "../load-chain.js";
import { type TransactionRecord } from "../node-api.js";
import { progressOf } from "../progress.js";
import { nodeApi, useDecoded, useNow, useTiming } from "../queries.js";

/** A token's name when it is readable text, else its bytes. */
const tokenName = ({ nameHex }: Token): string => {
  const text = nameHex.replace(/../gu, (byte) =>
    String.fromCharCode(Number.parseInt(byte, 16)),
  );
  if (nameHex === "") return "Unnamed token";
  return /^[\x20-\x7e]+$/u.test(text) ? text : nameHex;
};

const Holding = ({ output }: { readonly output: TransactionOutput }) => (
  <>
    <Code
      text={output.address}
      label="Address"
      href={`/address/${output.address}`}
      copy
    />
    <span className="flow-value">
      <Ada lovelace={output.lovelace} />
      {output.tokens.map((token) => (
        <small key={token.policyId + token.nameHex} title={token.policyId}>
          {token.quantity.toLocaleString()} {tokenName(token)}, token of policy{" "}
          {shorten(token.policyId)}
        </small>
      ))}
    </span>
  </>
);

const MAX_RESOLVED = 10;

const fetchDecoded = async (txHash: string) => {
  const record = await nodeApi.transaction(txHash);
  // A deposit's coin comes from Cardano, so no transaction here made it.
  if (record === undefined) return null;
  return (await loadChain()).decodeTransaction(record.tx);
};

/** Where the funds came from: read from the transactions that made them. */
const Inputs = ({
  inputs,
}: {
  readonly inputs: readonly OutputReference[];
}) => {
  const sources = useQueries({
    queries: inputs.slice(0, MAX_RESOLVED).map(({ txHash }) => ({
      queryKey: ["source", txHash],
      queryFn: () => fetchDecoded(txHash),
      staleTime: Infinity,
    })),
  });
  return (
    <ul className="flow">
      {inputs.map(({ txHash, outputIndex }, index) => {
        const source = sources[index]?.data;
        const output = source?.outputs[outputIndex];
        return (
          <li key={`${txHash}#${outputIndex.toString()}`}>
            {source === null ? (
              "Moved in from Cardano"
            ) : output === undefined ? (
              <span>
                Output {outputIndex} of{" "}
                <Code text={txHash} label="Source" href={`/tx/${txHash}`} />
              </span>
            ) : (
              <Holding output={output} />
            )}
          </li>
        );
      })}
    </ul>
  );
};

const Details = ({ tx }: { readonly tx: DecodedTransaction }) => (
  <>
    <div className="flows">
      <section className="panel" aria-labelledby="from-title">
        <div className="panel-head">
          <h2 id="from-title">From</h2>
        </div>
        <Inputs inputs={tx.inputs} />
      </section>
      <section className="panel" aria-labelledby="to-title">
        <div className="panel-head">
          <h2 id="to-title">To</h2>
        </div>
        <ul className="flow">
          {tx.outputs.map((output, index) => (
            <li key={index}>
              <Holding output={output} />
              {output.returned ? (
                <small className="fine">Back to the sender</small>
              ) : null}
            </li>
          ))}
        </ul>
      </section>
    </div>
    <section className="panel">
      <dl className="facts">
        <div>
          <dt>Amount moved</dt>
          <dd>
            <Ada lovelace={tx.moved} />
          </dd>
        </div>
        <div>
          <dt>Network fee</dt>
          <dd>
            <Ada lovelace={tx.fee} />
          </dd>
        </div>
        <div>
          <dt>Size</dt>
          <dd>{tx.byteLength.toLocaleString()} bytes</dd>
        </div>
        <div>
          <dt>Signed by</dt>
          <dd>
            {tx.signers.length === 0
              ? "No key"
              : tx.signers.map((hash) => (
                  <Code key={hash} text={hash} label="Key hash" copy />
                ))}
          </dd>
        </div>
      </dl>
    </section>
  </>
);

const Head = ({ record }: { readonly record: TransactionRecord }) => {
  const time = record.blockTime === null ? null : Date.parse(record.blockTime);
  const now = useNow();
  const { stages } = progressOf(
    { kind: "send", at: now },
    {
      kind: "transaction",
      status: {
        status: record.headLevel === "soft" ? "accepted" : "committed",
        headLevel: record.headLevel,
        blockTime: record.blockTime,
      },
    },
    now,
    useTiming(),
  );
  return (
    <section className="panel split">
      <dl className="facts">
        <div>
          <dt>Status</dt>
          <dd>
            <Level level={record.headLevel} />
            <span className="meaning">{LEVELS[record.headLevel].meaning}</span>
          </dd>
        </div>
        <div>
          <dt>Block</dt>
          <dd>
            {record.headerHash === null ? (
              "In the next one"
            ) : (
              <Code
                text={record.headerHash}
                label="Block"
                href={`/block/${record.headerHash}`}
                copy
              />
            )}
          </dd>
        </div>
        {time === null ? null : (
          <div>
            <dt>Time</dt>
            <dd>
              {formatTime(time)} (<TimeAgo time={time} />)
            </dd>
          </div>
        )}
      </dl>
      <Stages stages={stages} />
    </section>
  );
};

const Decoded = ({
  txHex,
  txHash,
}: {
  readonly txHex: string;
  readonly txHash: string;
}) => {
  const { data, error, refetch } = useDecoded(txHash, txHex);
  if (data !== undefined) return <Details tx={data} />;
  return (
    <section className="panel">
      {error === null ? (
        <Skeleton lines={5} />
      ) : (
        <LoadError error={error} retry={refetch} />
      )}
    </section>
  );
};

export const TransactionPage = ({ txHash }: { readonly txHash: string }) => {
  const { data, error, refetch } = useQuery({
    queryKey: ["transaction", txHash],
    queryFn: async () => (await nodeApi.transaction(txHash)) ?? null,
    refetchInterval: ({ state }) =>
      state.data === null || state.data?.headLevel === "soft" ? 3_000 : 60_000,
  });
  let body: ReactNode;
  if (data === undefined)
    body = (
      <section className="panel">
        {error === null ? (
          <Skeleton lines={5} />
        ) : (
          <LoadError error={error} retry={refetch} />
        )}
      </section>
    );
  else if (data === null)
    body = (
      <section className="panel">
        <Empty title="Midgard has no transaction with this hash">
          <p>
            Check the hash. If it was sent a moment ago, this page shows it as
            soon as it is accepted.
          </p>
        </Empty>
      </section>
    );
  else
    body = (
      <>
        <Head record={data} />
        <Decoded txHex={data.tx} txHash={txHash} />
      </>
    );
  return (
    <>
      <PageTitle title="Transaction">
        <Code text={txHash} label="Transaction hash" full copy />
      </PageTitle>
      {body}
    </>
  );
};
