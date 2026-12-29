---
name: writing-reports-and-prs
description: Write a Midgard pull request description or a report of finished work in plain English, with the context a reader who was not there needs, and with what was and was not checked. Use when opening or editing a pull request, reporting results, or explaining a problem or a decision to someone.
---

# Writing reports and pull requests

**Write for someone who was not there.** The reader does not know the names you made
up, the steps you took or what was said earlier.

- **Start with the outcome** in one or two sentences: what is now true, what it means
  for the reader, and anything they must do or decide.
- **Give the context before the detail.** For a problem: what should happen, what
  happens instead, who notices, and why.
- **Use plain English and full sentences.** Explain a term the first time you use it. No
  ticket labels, no invented names, no chains of abbreviations. A file name or symbol is
  a pointer for whoever wants to look; it does not explain anything.
- **Keep it short.** A report fits on one screen, and a pull request description is
  shorter than its diff. Leave out the story of how you got there.
- **For a decision**, describe the choices by what each one leads to, and recommend one.

## Say what you checked, exactly

- For each check: the command, how many tests passed, failed and were skipped, and
  whether it exited 0. "Green" without a count says nothing, because a filter that
  matches no test also exits 0.
- A skipped test, a missing tool or a timeout means "not checked". It is not a pass.
- List what you did not check and why, so the reader can judge the gap.
- Report every failure, including one you did not cause. Say how you know that it was
  there before.
- Separate what you saw from what you conclude.

## Pull requests

```markdown
## Summary

- <what changes, and for whom>
- <anything a reviewer would not expect from the title>

## Verification

- `<command>`: <N> passed, <N> failed, <N> skipped, exit <code>

Not checked: <what, and why>
```

- The title is an imperative sentence. Add a "Why" paragraph when the summary does not
  make it obvious.
- Working branches target `tx-validation` unless you were told otherwise.
- The repository is public. Leave out secrets, private repository names, and the names of
  people.
- Open, merge or comment only when asked.

## Handing work back

In this order: the outcome, the files changed and whether they are committed or pushed,
what you checked, what you did not check, decisions you took, and open questions. Leave
out a section that would be empty, except "not checked".
