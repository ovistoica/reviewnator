# reviewnator

Review pull requests from agents and peers in a git worktree, with Magit.

`reviewnator` checks a pull request out into its own **review worktree** next to your clone. Every change of the pull request shows as unstaged in Magit. You stage a hunk to mark it as reviewed. Because the review worktree is a real checkout, LSP, jump-to-definition and search work there as in any project.

While you read, you write **review notes** on hunks, lines, files or the description. Then you send them as one batch:

- **Agent review**: your own pull request, which an agent wrote. The batch goes to the [ECA](https://github.com/editor-code-assistant/eca-emacs) chat of that agent, or is copied as Markdown, so the agent can address the feedback.
- **Peer review**: a colleague's pull request. The batch is posted to the code host as comments, as drafts or published at once, and you give a verdict: approve, request changes, or close.

When the pull request gets new commits, a refresh brings them in and keeps the hunks you already reviewed.

Code hosts: Bitbucket Cloud (through the `bkt` CLI) and GitHub (through [`gh`](https://cli.github.com/)).

> Status: early (0.1.0), used daily by its author. Interfaces may change.

## Requirements

- Emacs 29.1 or newer, Magit 4, Transient
- git 2.43 or newer
- `bkt` for Bitbucket, `gh` for GitHub, logged in
- Optional: `eca` (agent reviews), `lsp-mode`, `magit-difftastic`, `markdown-mode`

## Install

With `package-vc` (Emacs 30+ `use-package`):

```emacs-lisp
(use-package reviewnator
  :vc (:url "https://github.com/ovistoica/reviewnator" :rev :newest)
  :bind ("C-x v p" . reviewnator-open))
```

With straight.el:

```emacs-lisp
(use-package reviewnator
  :straight (:host github :repo "ovistoica/reviewnator")
  :bind ("C-x v p" . reviewnator-open))
```

## Use

1. Copy the link of a pull request and run `reviewnator-open` (`C-x v p` above). It finds your clone, fetches the pull request into private refs, and opens the review worktree in Magit. No branch of your clone moves.
2. In the review status buffer:
   - `s` marks a hunk, a region or a file as reviewed; `u` takes it back.
   - `.` writes a review note on the thing at point.
   - `R` refreshes to the newest commits of the pull request.
   - `C-c r` opens the menu with every command: notes, submit, attach to a chat, verdict, toggle agent/peer review, finish.
3. Source files in the review worktree are read-only. `C-c r n` writes a note on the current line or region.
4. `C-c r s` submits the unsent notes. In a peer review, `C-c r V` gives the verdict.
5. `C-c r f` finishes the review and removes the worktree.

The prompt of `reviewnator-open` also lists your open reviews, so you can go back to one. With a prefix argument, a new review opens as the other kind (agent or peer).

## Options

`M-x customize-group RET reviewnator` lists them, among others:

- `reviewnator-clone-directories`: where your clones are, when Projectile does not know them.
- `reviewnator-hosts`: the code hosts to try.
- `reviewnator-background-check`: check for new commits when a review opens.
- `reviewnator-show-notes-under-code`: show notes under the code in source buffers.

## Words

`GLOSSARY.md` defines the words this package uses: review worktree, reviewed hunk, batch, target chat, verdict, and more.

## License

GPL-3.0-or-later. See `LICENSE`. This program comes with no warranty.
