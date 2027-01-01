// Runs before the first paint, so a dark page never flashes white.
(function () {
  var chosen = null;
  try {
    chosen = localStorage.getItem("midgard:theme");
  } catch (_) {
    // Storage is off: follow the system.
  }
  document.documentElement.dataset.theme =
    chosen === "dark" || chosen === "light"
      ? chosen
      : matchMedia("(prefers-color-scheme: dark)").matches
        ? "dark"
        : "light";
})();
