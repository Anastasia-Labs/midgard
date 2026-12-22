import { type ReactNode } from "react";

import { Code, CopyButton, PageTitle } from "../components/ui.js";
import { config, DOCS_REPOSITORY } from "../config.js";
import { formatDuration } from "../format.js";

const Snippet = ({
  title,
  children,
}: {
  readonly title: string;
  readonly children: string;
}) => (
  <figure className="snippet">
    <figcaption>
      {title}
      <CopyButton text={children} label={title} />
    </figcaption>
    <pre tabIndex={0}>
      <code>{children}</code>
    </pre>
  </figure>
);

const Question = ({
  title,
  children,
}: {
  readonly title: string;
  readonly children: ReactNode;
}) => (
  <section>
    <h2>{title}</h2>
    {children}
  </section>
);

const curl = `# Is the node up to date?
curl ${config.nodeUrl}/readyz

# The latest blocks
curl '${config.nodeUrl}/blocks?limit=5'

# What an address holds
curl '${config.nodeUrl}/utxos?address=addr_test1...'`;

const send = `import { LucidMidgard, MidgardNodeProvider } from "@al-ft/lucid-midgard";

const provider = await MidgardNodeProvider.create({
  endpoint: "${config.nodeUrl}",
});
const midgard = await LucidMidgard.new(provider, { networkId: 0 });
midgard.selectWallet.fromPrivateKey(key, address);

const tx = await midgard
  .newTx()
  .pay.ToAddress(recipient, { lovelace: 5_000_000n })
  .complete();
const signed = await tx.sign.withWallet().complete();
const sent = await signed.submit();
await sent.awaitStatus({ until: "accepted" });`;

export const AboutPage = () => {
  const maturity = formatDuration(config.timing.blockMaturityMs);
  return (
    <div className="prose">
      <PageTitle title="How it works">
        <p className="lead">
          Midgard takes transactions off Cardano, runs them quickly, and writes
          the result back to Cardano.
        </p>
      </PageTitle>
      <Question title="Move in">
        <p>
          Your Cardano wallet locks ADA in Midgard's contract. After about{" "}
          {formatDuration(config.timing.eventWaitMs)}, a Midgard block takes it
          and the same amount appears in your Midgard balance.
        </p>
      </Question>
      <Question title="Send">
        <p>
          Midgard accepts a transaction in about a second, and the recipient can
          spend it right away. The next block writes it to Cardano. Until then
          you rely on the operator making the block to keep its word.
        </p>
      </Question>
      <Question title="Move out">
        <p>
          You ask on Cardano, a Midgard block records the request, and after{" "}
          {maturity} Cardano pays your wallet. In that time anyone can check the
          block and prove it wrong; a wrong block is removed, and its operator
          loses a deposit.
        </p>
      </Question>
      <Question title="Your key">
        <p>
          Cardano wallets cannot sign Midgard transactions, so this site makes a
          key from a message your wallet signs. The key stays in this browser.
          The site's server never sees it. Anyone who gets that signature or
          your backup key can take your Midgard funds, so sign the message only
          here:
        </p>
        <p>
          <code>{config.origin}</code>
        </p>
      </Question>
      <Question title="For developers">
        <p>
          The public node answers JSON over HTTP from any origin. Please stay
          under 30 requests a second.
        </p>
        <dl className="facts">
          <div>
            <dt>Endpoint</dt>
            <dd>
              <Code text={config.nodeUrl} label="Endpoint" full copy />
            </dd>
          </div>
          <div>
            <dt>Network</dt>
            <dd>{config.network}</dd>
          </div>
          <div>
            <dt>Deployment id</dt>
            <dd>
              <Code
                text={config.hubOraclePolicyId}
                label="Deployment id"
                full
                copy
              />
            </dd>
          </div>
        </dl>
        <Snippet title="Read the network">{curl}</Snippet>
        <Snippet title="Send with TypeScript">{send}</Snippet>
        <p>
          <code>@al-ft/lucid-midgard</code> and the rest of the code live in{" "}
          <a href={DOCS_REPOSITORY} rel="noreferrer">
            the public repository
          </a>
          , with the command line tool for moving funds in and out.
        </p>
      </Question>
    </div>
  );
};
