import { type ReactNode, useEffect, useRef, useState } from "react";
import { Link, useLocation } from "wouter";

import { config, DISCORD, DOCS_REPOSITORY, FAUCET } from "../config.js";
import { Icon, type IconName } from "./icons.js";

type NavigationItem = {
  readonly href: string;
  readonly name: string;
  readonly icon: IconName;
};

const PAGES: readonly NavigationItem[] = [
  { href: "/status", name: "Status", icon: "pulse" },
  { href: "/about", name: "About", icon: "book" },
];
/** Sites of their own, beside this one. */
const APPS: readonly NavigationItem[] = [
  { href: config.walletUrl, name: "Wallet", icon: "wallet" },
  { href: config.explorerUrl, name: "Explorer", icon: "blocks" },
  { href: FAUCET, name: "Faucet", icon: "drop" },
];

const Navigation = ({ className }: { readonly className: string }) => {
  const [path] = useLocation();
  return (
    <nav className={className} aria-label="Pages">
      {APPS.map(({ href, name, icon }) => (
        <a key={href} href={href}>
          <Icon name={icon} />
          <span>{name}</span>
        </a>
      ))}
      {PAGES.map(({ href, name, icon }) => (
        <Link
          key={href}
          href={href}
          aria-current={href === path ? "page" : undefined}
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
