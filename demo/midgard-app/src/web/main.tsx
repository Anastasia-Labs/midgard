import "@fontsource-variable/inter/wght.css";
import "@fontsource-variable/space-grotesk/wght.css";
import "@fontsource-variable/jetbrains-mono/wght.css";
import "./styles.css";

import { QueryClientProvider } from "@tanstack/react-query";
import { StrictMode } from "react";
import { createRoot } from "react-dom/client";
import { Link, Route, Switch } from "wouter";

import { Shell } from "./components/shell.js";
import { Empty, PageTitle } from "./components/ui.js";
import { AboutPage } from "./pages/about.js";
import { FaucetPage } from "./pages/faucet.js";
import { HomePage } from "./pages/home.js";
import { StatusPage } from "./pages/status.js";
import { queryClient } from "./queries.js";

const NotFound = () => (
  <>
    <PageTitle title="Page not found" />
    <Empty title="There is nothing at this address">
      <p>
        <Link href="/">Go to the start page</Link>
      </p>
    </Empty>
  </>
);

createRoot(document.getElementById("root")!).render(
  <StrictMode>
    <QueryClientProvider client={queryClient}>
      <Shell>
        <Switch>
          <Route path="/" component={HomePage} />
          <Route path="/faucet" component={FaucetPage} />
          <Route path="/status" component={StatusPage} />
          <Route path="/about" component={AboutPage} />
          <Route component={NotFound} />
        </Switch>
      </Shell>
    </QueryClientProvider>
  </StrictMode>,
);
