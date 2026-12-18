# Name the package `reviewnator`

The package was built as `pr-review` inside an Emacs configuration. It moved to its own repository on 2026-12-18 and was renamed `reviewnator`.

MELPA already has blahgeek's `pr-review` (github.com/blahgeek/emacs-pr-review). It uses the same package name, the same feature names and the same `pr-review-` symbol prefix. So this package could not go to MELPA under that name, and the two could not be installed together: one would hide the other on the `load-path`.

`magit-pr-review` was the first replacement. It was rejected for two reasons. blahgeek's package is also built on Magit (`magit-section`, `magit-diff`), so the name suggests a Magit flavour of it. And the name leaves out what makes this package different: a **Review worktree** where the reviewer explores the code with LSP, and **Agent reviews** whose notes go back to the agent that wrote the pull request.

`reviewnator` is free on MELPA, GNU ELPA and GitHub, is easy to search for, and its prefix is only two characters longer than `pr-review`.

## Consequences

- Every symbol, feature and file starts with `reviewnator`.
- The on-disk names changed too: `reviewnator.eld`, `reviewnator-notes.eld` and `refs/reviewnator/<id>/*`. Reviews opened under the old name were moved once, with a script that was not shipped.
- The name of the worktree directory, `<repo>-worktrees/review-<id>`, did not change.
