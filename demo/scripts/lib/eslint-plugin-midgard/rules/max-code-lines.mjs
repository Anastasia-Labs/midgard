// A source file may hold at most 1,000 lines of code.
//
// This is ESLint's own `max-lines`, with blank lines and comments not
// counted, under a message that says what to do. The limit is meant to catch
// a file that has taken on several responsibilities, so it has no exceptions
// and no baseline: `eslint.config.mjs` turns it off for tests, generated files
// and declaration files, and every other file is split.

import { builtinRules } from "eslint/use-at-your-own-risk";

const maxLines = builtinRules.get("max-lines");

export default {
  meta: {
    ...maxLines.meta,
    docs: { description: "Limit a source file to 1,000 lines of code." },
    defaultOptions: [{ max: 1000, skipBlankLines: true, skipComments: true }],
    messages: {
      exceed:
        "This file has {{actual}} lines of code (blank lines and comments not counted); the limit is {{max}}. Fix: Do not trim lines. Move one responsibility into its own module, in a separate commit; the `splitting-oversized-modules` skill (.agents/skills/splitting-oversized-modules/SKILL.md) says how.",
    },
  },
  create: maxLines.create,
};
