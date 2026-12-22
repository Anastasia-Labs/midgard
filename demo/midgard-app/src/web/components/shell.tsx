import { type ReactNode, useEffect, useRef, useState } from "react";
import { Link, useLocation } from "wouter";

import { DISCORD, DOCS_REPOSITORY } from "../config.js";
import { useSession } from "../session.js";
import { useDoors } from "../wallet/doors.js";
import { Icon, type IconName } from "./icons.js";

const PAGES: readonly {
  readonly href: string;
  readonly name: string;
  readonly icon: IconName;
  readonly owns: RegExp;
}[] = [
  { href: "/", name: "Wallet", icon: "wallet", owns: /^\/$/u },
  {
    href: "/explorer",
    name: "Explorer",
    icon: "blocks",
    owns: /^\/(?:explorer|block|tx|address|move)/u,
  },
  { href: "/status", name: "Status", icon: "pulse", owns: /^\/status/u },
  { href: "/about", name: "How it works", icon: "book", owns: /^\/about/u },
];

const Navigation = ({ className }: { readonly className: string }) => {
  const [path] = useLocation();
  return (
    <nav className={className} aria-label="Pages">
      {PAGES.map(({ href, name, icon, owns }) => (
        <Link
          key={href}
          href={href}
          aria-current={owns.test(path) ? "page" : undefined}
        >
          <Icon name={icon} />
          <span>{name}</span>
        </Link>
      ))}
    </nav>
  );
};

const ThemeButton = () => {
  const [theme, setTheme] = useState(
    () => document.documentElement.dataset.theme ?? "light",
  );
  const next = theme === "dark" ? "light" : "dark";
  return (
    <button
      type="button"
      className="icon-button"
      aria-label={`Use the ${next} theme`}
      onClick={() => {
        document.documentElement.dataset.theme = next;
        try {
          localStorage.setItem("midgard:theme", next);
        } catch {
          // Storage is off: the choice lasts until the page closes.
        }
        setTheme(next);
      }}
    >
      <Icon name={theme === "dark" ? "sun" : "moon"} />
    </button>
  );
};

const WalletButton = () => {
  const { restoring, wallet, account } = useSession();
  const { connect, showAccount } = useDoors();
  if (wallet === null)
    return (
      <button
        type="button"
        className="wallet-button"
        disabled={restoring}
        onClick={connect}
      >
        {restoring ? "Connecting" : "Connect wallet"}
      </button>
    );
  return (
    <button
      type="button"
      className="wallet-button wallet-connected"
      onClick={showAccount}
      aria-label={`Your account, ${account === null ? "locked" : "unlocked"}`}
    >
      {wallet.icon === undefined ? null : (
        <img src={wallet.icon} alt="" width="18" height="18" />
      )}
      <span>{wallet.name}</span>
      <Icon name={account === null ? "lock" : "unlock"} />
    </button>
  );
};

/** Moves reading position to the new page, as a full page load would. */
const useFocusOnNavigation = () => {
  const [path] = useLocation();
  const main = useRef<HTMLElement>(null);
  const first = useRef(true);
  useEffect(() => {
    if (first.current) {
      first.current = false;
      return;
    }
    window.scrollTo(0, 0);
    main.current?.focus({ preventScroll: true });
  }, [path]);
  return main;
};

export const Shell = ({ children }: { readonly children: ReactNode }) => {
  const main = useFocusOnNavigation();
  return (
    <>
      <a className="skip" href="#main">
        Skip to content
      </a>
      <header className="top">
        <div className="top-inner">
          <Link href="/" className="logo" aria-label="Midgard, home">
            <img className="on-light" src="/logo-light.webp" alt="" />
            <img className="on-dark" src="/logo-dark.webp" alt="" />
          </Link>
          <span className="network-tag">Preprod test network</span>
          <Navigation className="nav" />
          <div className="top-end">
            <ThemeButton />
            <WalletButton />
          </div>
        </div>
      </header>
      <main id="main" ref={main} tabIndex={-1}>
        {children}
      </main>
      <footer className="foot">
        <div className="foot-inner">
          <p>
            Test network. The ADA here has no value, and the network may be
            reset.
          </p>
          <p>
            <a href={DOCS_REPOSITORY} rel="noreferrer">
              Source code
            </a>
            <a href={DISCORD} rel="noreferrer">
              Get help on Discord
            </a>
          </p>
        </div>
      </footer>
      <Navigation className="tabs" />
    </>
  );
};
