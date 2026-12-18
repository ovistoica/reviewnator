# AGENTS.md — reviewnator

**Stack:** an Emacs Lisp package, built and tested with [Eask](https://emacs-eask.github.io/) and [buttercup](https://github.com/jorgenschaefer/emacs-buttercup). The words of the domain are in `GLOSSARY.md`; use them in code, docstrings and messages.

## Commands
- **Setup, once:** `npm install -g @emacs-eask/cli`, then `eask install-deps --dev`.
- **Compile:** `eask compile`
- **Lint:** `eask lint checkdoc` and `eask lint package`
- **All tests:** `eask test buttercup`
- **One test file:** `eask test buttercup test/reviewnator-git-test.el`
- Run these with batch Emacs through eask, never in a running Emacs. Delete the `*.elc` files that `eask compile` writes (`rm -f *.elc test/*.elc`); they are ignored, and stale ones shadow the sources.
- CI (`.github/workflows/test.yml`) runs compile, both lints and the tests on each push and pull request.

## Layout
- `reviewnator.el`: the entry, commands and the `C-c r` menu.
- `reviewnator-git.el`: plain git only; the review worktree, private refs and state files.
- `reviewnator-host.el`: the code host seam (generic functions). `reviewnator-bitbucket.el` and `reviewnator-github.el` are its adapters; they are the only files that run `bkt` and `gh`.
- `reviewnator-notes.el`: review notes, batches and sent marks.
- `reviewnator-magit.el`: Magit sections, staging, and the glue to ECA and magit-difftastic.
- `test/`: one `*-test.el` per area, plus the helpers `reviewnator-fixture.el`, `reviewnator-status-fixture.el` and `reviewnator-fake-host.el`.

## Code style
- **File skeleton:** `;;; reviewnator-foo.el --- Summary -*- lexical-binding: t; -*-`, the copyright and GPL notice, `;;; Commentary:`, `;;; Code:`, and `(provide 'reviewnator-foo)` matching the file name.
- **Naming:** every symbol starts with `reviewnator-` (public) or `reviewnator--` (private); package-lint enforces it. Predicates end in `-p`.
- **Formatting:** 2-space indent; lines ≤ 100 columns, except line 1 of `reviewnator.el`, which must hold the package summary; docstring lines ≤ 80.
- **Docstrings:** on every `defun`, `defvar`, `defcustom` and `defconst`; checkdoc must pass. User options are `defcustom` with `:type` and `:group 'reviewnator`.
- **Dependencies:** hard ones (`magit`, `transient`) go in `Package-Requires` and `Eask`. Optional ones (`lsp-mode`, `cider`, `eca`, `magit-difftastic`, `markdown-mode`) are used through `declare-function` and `fboundp`/`featurep` checks, never a top-level `require`.
- **Errors:** `user-error` for what the user can fix; `condition-case` around risky operations; `message` for information.
- **Compatibility:** Emacs 29.1 and Magit 4. A review opened by an older version must keep working; when an on-disk format changes, read the old one too.

## Work tracking
- New work is tracked in GitHub issues on `ovistoica/reviewnator`.
- `.scratch/` is untracked: the old local tickets, specs and prototypes, kept as an archive.
- Commits use Conventional Commits (`feat:`, `fix:`, `refactor:` …).
