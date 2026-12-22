import { Icon } from "../components/icons.js";
import { Code, Dialog } from "../components/ui.js";
import { useSession } from "../session.js";
import { BackupKey } from "./backup-key.js";

export const AccountDialog = ({
  onClose,
  onOpenAccount,
}: {
  readonly onClose: () => void;
  readonly onOpenAccount: () => void;
}) => {
  const { wallet, accountAddress, account, lock, disconnect } = useSession();
  if (wallet === null) return null;
  return (
    <Dialog title="Your account" onClose={onClose}>
      <dl className="facts">
        <div>
          <dt>On Midgard</dt>
          <dd>
            {accountAddress === null ? (
              "Not opened yet"
            ) : (
              <Code text={accountAddress} label="Your Midgard address" copy />
            )}
          </dd>
        </div>
        <div>
          <dt>On Cardano, in {wallet.name}</dt>
          <dd>
            <Code text={wallet.address} label="Your Cardano address" copy />
          </dd>
        </div>
      </dl>
      {account === null ? (
        <button
          type="button"
          className="button button-midgard"
          onClick={onOpenAccount}
        >
          <Icon name="unlock" />
          {accountAddress === null ? "Open my Midgard account" : "Unlock"}
        </button>
      ) : (
        <>
          <BackupKey account={account} />
          <button type="button" className="button" onClick={lock}>
            <Icon name="lock" />
            Lock account
          </button>
        </>
      )}
      <button
        type="button"
        className="button-quiet"
        onClick={() => {
          disconnect();
          onClose();
        }}
      >
        Disconnect {wallet.name}
      </button>
    </Dialog>
  );
};
