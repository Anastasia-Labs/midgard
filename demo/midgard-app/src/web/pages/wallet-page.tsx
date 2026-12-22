/** The wallet once a Cardano wallet is connected. */
import { type KeyboardEvent, useState } from "react";

import { useActivity } from "../activity.js";
import { Icon } from "../components/icons.js";
import { Roots } from "../components/roots.js";
import { Ada, Code, LoadError, PageTitle } from "../components/ui.js";
import { useCardanoBalance } from "../queries.js";
import { type ConnectedWallet, useSession } from "../session.js";
import { ActivityList } from "../wallet/activity-list.js";
import { useDoors } from "../wallet/doors.js";
import { Faucet } from "../wallet/faucet.js";
import { useFunds, useReceipts } from "../wallet/funds.js";
import { MoveIn } from "../wallet/move-in.js";
import { MoveOut } from "../wallet/move-out.js";
import { Send } from "../wallet/send.js";

const Balance = ({
  lovelace,
  error,
  retry,
}: {
  readonly lovelace: bigint | undefined;
  readonly error: unknown;
  readonly retry: () => unknown;
}) => {
  if (lovelace !== undefined)
    return (
      <p className="balance">
        <Ada lovelace={lovelace} />
      </p>
    );
  if (error !== null) return <LoadError error={error} retry={retry} />;
  return (
    <p className="balance balance-loading" role="status">
      <span className="sr-only">Reading the balance</span>
    </p>
  );
};

const Balances = ({ wallet }: { readonly wallet: ConnectedWallet }) => {
  const { accountAddress } = useSession();
  const { openAccount, showAccount } = useDoors();
  const funds = useFunds(accountAddress);
  const cardano = useCardanoBalance(wallet);
  useReceipts(accountAddress, funds.data?.coins);
  const isNew =
    useActivity(accountAddress).length === 0 &&
    cardano.data !== undefined &&
    cardano.data < 5_000_000n;
  return (
    <section className="ground" aria-label="Your balances">
      <div className="ground-above">
        <h2>On Midgard</h2>
        {accountAddress === null ? (
          <div className="ground-invite">
            <p>
              Open your account to hold and send funds here. It takes two free
              signatures.
            </p>
            <button
              type="button"
              className="button-quiet"
              onClick={() => void openAccount()}
            >
              Open my account
            </button>
          </div>
        ) : (
          <>
            <Balance
              lovelace={funds.data?.total}
              error={funds.error}
              retry={funds.refetch}
            />
            {funds.data === undefined || funds.data.leaving === 0n ? null : (
              <p className="fine">
                <Ada lovelace={funds.data.leaving} /> of it is moving to Cardano
              </p>
            )}
            <div className="ground-foot">
              <Code text={accountAddress} label="Your Midgard address" copy />
              <button
                type="button"
                className="link-button"
                aria-label="Manage your account"
                onClick={showAccount}
              >
                Manage
              </button>
            </div>
          </>
        )}
      </div>
      <div className="ground-below">
        <Roots />
        <h2>On Cardano</h2>
        <Balance
          lovelace={cardano.data}
          error={cardano.error}
          retry={cardano.refetch}
        />
        <div className="ground-foot">
          <Code text={wallet.address} label="Your Cardano address" copy />
          <span>{wallet.name}</span>
        </div>
        {isNew ? (
          <p className="ground-hint">
            Start here: get free test ADA, then move some to Midgard.
          </p>
        ) : null}
        {cardano.data === undefined ? null : (
          <Faucet wallet={wallet} balance={cardano.data} />
        )}
      </div>
    </section>
  );
};

const ACTIONS = [
  { id: "in", name: "Move in", icon: "up" },
  { id: "send", name: "Send", icon: "right" },
  { id: "out", name: "Move out", icon: "down" },
] as const;

type ActionId = (typeof ACTIONS)[number]["id"];

const Actions = ({ wallet }: { readonly wallet: ConnectedWallet }) => {
  const [active, setActive] = useState<ActionId>("in");
  const onKeyDown = (event: KeyboardEvent) => {
    const step = { ArrowRight: 1, ArrowLeft: -1 }[event.key];
    if (step === undefined) return;
    const index = ACTIONS.findIndex(({ id }) => id === active);
    const next = ACTIONS[(index + step + ACTIONS.length) % ACTIONS.length]!;
    setActive(next.id);
    document.getElementById(`tab-${next.id}`)?.focus();
  };
  return (
    <section className="panel actions" aria-label="Move funds">
      <div role="tablist" aria-label="What to do" onKeyDown={onKeyDown}>
        {ACTIONS.map(({ id, name, icon }) => (
          <button
            key={id}
            id={`tab-${id}`}
            type="button"
            role="tab"
            aria-selected={id === active}
            aria-controls="action"
            tabIndex={id === active ? 0 : -1}
            onClick={() => setActive(id)}
          >
            <Icon name={icon} />
            {name}
          </button>
        ))}
      </div>
      <div
        id="action"
        role="tabpanel"
        aria-labelledby={`tab-${active}`}
        className="action"
      >
        {active === "in" ? <MoveIn wallet={wallet} /> : null}
        {active === "send" ? <Send /> : null}
        {active === "out" ? <MoveOut wallet={wallet} /> : null}
      </div>
    </section>
  );
};

export const WalletPage = ({
  wallet,
}: {
  readonly wallet: ConnectedWallet;
}) => {
  const { accountAddress } = useSession();
  return (
    <div className="wallet">
      <PageTitle title="Wallet" />
      <Balances wallet={wallet} />
      <Actions wallet={wallet} />
      <ActivityList address={accountAddress} />
    </div>
  );
};
