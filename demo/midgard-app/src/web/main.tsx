import "@fontsource-variable/inter/wght.css";
import "@fontsource-variable/space-grotesk/wght.css";
import "@fontsource-variable/jetbrains-mono/wght.css";
import "./styles.css";

import { QueryClientProvider } from "@tanstack/react-query";
import { lazy, StrictMode, Suspense } from "react";
import { createRoot } from "react-dom/client";
import { Link, Route, Switch } from "wouter";

import { Shell } from "./components/shell.js";
import { Empty, PageTitle, Skeleton } from "./components/ui.js";
import { AboutPage } from "./pages/about.js";
import { BlockPage } from "./pages/block.js";
import { ExplorerPage } from "./pages/explorer.js";
import { HomePage } from "./pages/home.js";
import { MovePage } from "./pages/move.js";
import { StatusPage } from "./pages/status.js";
import { queryClient } from "./queries.js";
import { SessionProvider } from "./session.js";
import { DoorsProvider } from "./wallet/doors.js";

const TransactionPage = lazy(async () => ({
  default: (await import("./pages/transaction.js")).TransactionPage,
}));
const AddressPage = lazy(async () => ({
  default: (await import("./pages/address.js")).AddressPage,
}));

const NotFound = () => (
  <>
    <PageTitle title="Page not found" />
    <Empty title="There is nothing at this address">
      <p>
        <Link href="/">Go to the wallet</Link> or{" "}
        <Link href="/explorer">search the explorer</Link>.
      </p>
    </Empty>
  </>
);

createRoot(document.getElementById("root")!).render(
  <StrictMode>
    <QueryClientProvider client={queryClient}>
      <SessionProvider>
        <DoorsProvider>
          <Shell>
            <Suspense fallback={<Skeleton lines={8} />}>
              <Switch>
                <Route path="/" component={HomePage} />
                <Route path="/explorer" component={ExplorerPage} />
                <Route path="/status" component={StatusPage} />
                <Route path="/about" component={AboutPage} />
                <Route path="/block/:hash">
                  {({ hash }) => <BlockPage headerHash={hash} />}
                </Route>
                <Route path="/tx/:hash">
                  {({ hash }) => <TransactionPage txHash={hash} />}
                </Route>
                <Route path="/address/:address">
                  {({ address }) => <AddressPage address={address} />}
                </Route>
                <Route path="/move/:hash">
                  {({ hash }) => <MovePage cardanoTxHash={hash} />}
                </Route>
                <Route component={NotFound} />
              </Switch>
            </Suspense>
          </Shell>
        </DoorsProvider>
      </SessionProvider>
    </QueryClientProvider>
  </StrictMode>,
);
