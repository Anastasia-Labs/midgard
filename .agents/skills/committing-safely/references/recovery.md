# Recovering from a bad commit

- **A commit took in someone else's files and is not pushed.** While it is still
  `HEAD`, run `git reset --soft HEAD^`. The working tree does not change. The index
  keeps the committed content, so files that were only partly staged are now fully
  staged. Commit your own paths again and tell the owner of the others.
- **It is already pushed.** Do not rewrite shared history. Report it. A revert is a new
  commit.
- **Your committed paths still show as staged changes that undo the commit.** The index
  was not updated. Run `git reset -q -- <the committed paths>`.
- **Files were deleted by mistake.** Commit nothing until they are back.
  `git restore -- <path>` takes a file from the index. Git cannot restore a file that
  was never added.
- **A merge lost its second parent.** `git reset` during a merge drops the merge state.
  Check a merge commit with `git show -s --format=%P HEAD`; it must print two hashes.
