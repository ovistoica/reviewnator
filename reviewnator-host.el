;;; reviewnator-host.el --- The code host seam of reviewnator -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Ovi Stoica
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is not part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Every operation of reviewnator on a code host, such as Bitbucket, goes
;; through the generic functions here.  Each takes the host symbol first,
;; and each host is an adapter of `(eql HOST)' methods:
;; `reviewnator-bitbucket' is the Bitbucket adapter, `reviewnator-github' the
;; GitHub adapter.  This module holds the generics and the host registry;
;; it calls no host and runs neither `bkt' nor `gh'.
;;
;; The facts plist of a pull request is what shared code reads of it,
;; never the host's JSON: :title, :author, :author-id (a string or a
;; number, compared with `equal' to `reviewnator-host-current-user'),
;; :description, :state (the symbol `open', `merged' or `closed', or the
;; host's string for a state reviewnator refuses, which the host's check
;; refuses before shared code sees it), :source and :destination (branch
;; names), :source-hash and :destination-hash (short or full hashes,
;; compared as prefixes of full SHAs), :source-repository, :from-fork
;; (non-nil when the source repository is not the pull request's
;; repository) and :closed-by (the name of who merged or closed it).
;; `reviewnator-host-state-name' gives the host's word for a state.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)

(defcustom reviewnator-hosts '(bitbucket github)
  "The code hosts whose pull request links reviewnator reads, in order.
Parsing a link tries each host in turn; the first that parses it owns
the link.  Each host is a symbol with methods of the generics of
`reviewnator-host'."
  :type '(repeat symbol)
  :group 'reviewnator)

(define-error 'reviewnator-host-error "Code host request failed")

(defconst reviewnator-host-closed-states '(merged closed)
  "The :state values of the facts of a pull request that is closed.
Compare with `memq': a state is a symbol.")

(defconst reviewnator-host-bitbucket-states
  '(("OPEN" . open) ("MERGED" . merged) ("DECLINED" . closed))
  "Alist from a `state' string of the Bitbucket API to its :state symbol.
The Bitbucket adapter reads the API's states with it.  A `reviewnator.eld'
written before states were symbols stores these strings, so
`reviewnator-git-read-state' reads old state files with it too.")

(defconst reviewnator-host-default 'bitbucket
  "The code host of a review that names none: Bitbucket.
A `reviewnator.eld' written before GitHub was a code host has no :host,
and callers from that time pass no host; both mean Bitbucket.")

(defun reviewnator-host-of (state)
  "Return the code host of the review whose `reviewnator.eld' is STATE.
It is the symbol of :host; a review without it is a review on
`reviewnator-host-default'."
  (or (plist-get state :host) reviewnator-host-default))

;;;; The generics

(cl-defgeneric reviewnator-host-name (host)
  "Return the name of HOST for a user, such as \"Bitbucket\".")

(cl-defgeneric reviewnator-host-state-name (host state)
  "Return the word of HOST for STATE, for a user.
STATE is the :state of the facts of a pull request: `open', `merged' or
`closed'.  Bitbucket says \"declined\" for `closed'.")

(cl-defgeneric reviewnator-host-parse-link (host text)
  "Parse TEXT as the link of a pull request of HOST.
Return (:workspace WS :repo REPO :id ID), with ID a number, or nil.")

(cl-defgeneric reviewnator-host-link (host workspace repo id)
  "Return the canonical link of pull request ID of WORKSPACE/REPO on HOST.")

(cl-defgeneric reviewnator-host-remote-names-p (host url workspace repo)
  "Return non-nil when the remote URL names WORKSPACE/REPO of HOST.
It chooses the local clone of a pull request, and the remote of a
review that it fetches from.")

(cl-defgeneric reviewnator-host-pull-request (host workspace repo id &optional callback)
  "Read pull request ID of WORKSPACE/REPO from HOST and return its facts.
The facts are a plist; see the Commentary of `reviewnator-host'.  A failed
read signals a `reviewnator-host-error' with the data
\(:kind KIND :err TEXT :path WHAT).  With CALLBACK, read asynchronously
and return the process or nil; CALLBACK gets the facts and nil, or nil
and the error data.")

(cl-defgeneric reviewnator-host-current-user (host)
  "Return the id of the user authenticated on HOST.
It compares with the :author-id of the facts.  A failed read signals a
`reviewnator-host-error'.")

(cl-defgeneric reviewnator-host-check (host workspace repo id facts)
  "Signal a `user-error' when pull request ID of WORKSPACE/REPO is not reviewable.
FACTS are its facts from HOST.  It runs before open and refresh: a pull
request in a state reviewnator does not know is refused, and on a host
that cannot fetch it (Bitbucket), a pull request from a fork.")

(cl-defgeneric reviewnator-host-fetch-refspecs (host workspace repo id facts)
  "Return what to fetch for pull request ID of WORKSPACE/REPO on HOST.
FACTS are its facts.  Return nil to fetch the branches :source and
:destination of FACTS, else (:fetch-source S :fetch-destination D), what
to fetch in their place.  Each of S and D is a branch name, a full ref
such as `refs/pull/7/head', or a full commit SHA.  A failure is a
`user-error'.")

(cl-defgeneric reviewnator-host-post-comment (host workspace repo id commit place body drafts)
  "Post one comment with BODY on pull request ID of WORKSPACE/REPO on HOST.
COMMIT is the full SHA of the reviewed commit, the commit the comment
is about; a host may ignore it.
PLACE is a neutral place: nil for the pull request, (:file F) for a
whole file, or (:file F :side SIDE :first N :last M) for lines N to M
of F on SIDE, `new' or `old'; see `reviewnator-notes-comment-place'.
With DRAFTS non-nil, ask for a draft comment, which only its author
sees until it is published on the host.  Return (:id ID :link LINK
:pending PENDING): the comment's id, its link in the browser and
whether it is still a draft.  A failure signals a
`reviewnator-host-error' with the data (:kind KIND :err TEXT :path WHAT).")

(cl-defgeneric reviewnator-host-verdicts (host)
  "Return the verdicts HOST offers, in the order a user sees them.
Each is a plist (:verdict SYMBOL :label LABEL :report TEXT :confirm
QUESTION): SYMBOL is a verdict of `reviewnator-host-verdict', LABEL its
choice, TEXT the report after `#N ', such as \"approved\".  :confirm,
when present, is a `yes-or-no-p' question asked before the verdict,
with %s for the id of the pull request.")

(cl-defgeneric reviewnator-host-verdict (host workspace repo id commit verdict)
  "Give VERDICT on pull request ID of WORKSPACE/REPO on HOST.
VERDICT is `approve', `request-changes', `comment' (publish the draft
comments with no decision) or `close' (close it unmerged); a host
offers those of `reviewnator-host-verdicts'.  COMMIT is the full SHA of
the reviewed commit, the one the verdict is about, or nil when it is
unknown; a host may ignore it.  The value is not used.  A
failure signals a `reviewnator-host-error' with the data
\(:kind KIND :err TEXT :path WHAT).")

(cl-defgeneric reviewnator-host-waiting-drafts (host workspace repo id)
  "Return how many draft comments of the reviewer wait on HOST.
They wait on pull request ID of WORKSPACE/REPO.  Return nil when HOST
cannot tell; shared code then counts the notes posted as drafts.")

(cl-defgeneric reviewnator-host-capabilities (host)
  "Return the capabilities of HOST, a plist of flags.
:publish-drafts non-nil means that a verdict publishes the reviewer's
draft comments; without it, drafts wait for the host's browser.
:drafts-block-publishing non-nil means that HOST refuses a published
comment while draft comments of the reviewer wait.")

(cl-defgeneric reviewnator-host-error-message (host id what text)
  "Return the `user-error' text for pull request ID when WHAT failed on HOST.
WHAT names the step, such as \"fetch\" or \"Bitbucket request\".  TEXT is
the error output of the step: the :err of a `reviewnator-host-error', or
the error output of git.")

;;;; Shared checks

(defun reviewnator-host-check-state (host id facts)
  "Signal a `user-error' when pull request ID is in no state reviewnator knows.
FACTS are its facts from HOST.  The text names the known states in
HOST's words; see `reviewnator-host-state-name'."
  (let ((state (plist-get facts :state)))
    (unless (memq state '(open merged closed))
      (let ((name (lambda (known) (reviewnator-host-state-name host known))))
        ;; The text ends with a period, so it goes through "%s".
        (user-error "%s" (format "#%s is %s. reviewnator knows only %s, %s and %s pull requests."
                                 id state (funcall name 'open) (funcall name 'merged)
                                 (funcall name 'closed)))))))

(defun reviewnator-host-from-fork-p (source-repository repository)
  "Return non-nil when SOURCE-REPOSITORY is not REPOSITORY.
Both are full names, such as \"owner/repo\", compared ignoring case.  A
nil SOURCE-REPOSITORY, such as a deleted fork's, is a fork."
  (not (and source-repository repository
            (string= (downcase source-repository) (downcase repository)))))

;;;; Waiting for a call

;; Emacs runs the sentinel of a finished process only when no other
;; input is waiting.  While another process keeps sending output, as an
;; ECA chat or a language server does, the sentinel may wait for a long
;; time, or for ever.  A synchronous call to a code host therefore does
;; not wait for the sentinel: once its process has ended, it finishes
;; the call itself.

(defun reviewnator-host-finish-once (finish)
  "Return a function of a process that calls FINISH with it only once.
The adapters run the end of a call to their code host through it, from
the sentinel or from `reviewnator-host-wait', whichever comes first."
  (let ((finished nil))
    (lambda (process)
      (unless finished
        (setq finished t)
        (funcall finish process)))))

(defun reviewnator-host-wait (process finish done-p)
  "Wait until DONE-P returns non-nil, for the call to a code host in PROCESS.
FINISH is the function of `reviewnator-host-finish-once' that ends the
call; its sentinel calls it too.  Once PROCESS has ended, read the rest
of its output and call FINISH, without waiting for the sentinel.  On a
quit or an error, delete PROCESS when it still runs."
  (unwind-protect
      (while (not (funcall done-p))
        (if (process-live-p process)
            (accept-process-output process 0.05)
          (while (accept-process-output process 0 nil t))
          (funcall finish process)))
    (when (process-live-p process)
      (delete-process process))))

;;;; The registry

(defun reviewnator-host-read-link (text)
  "Parse TEXT as a pull request link of a host of `reviewnator-hosts'.
Try each host in order; the first that parses TEXT owns it.  Return
\(:host HOST :workspace WS :repo REPO :id ID), or nil."
  (seq-some (lambda (host)
              (when-let* ((parsed (reviewnator-host-parse-link host text)))
                (cons :host (cons host parsed))))
            reviewnator-hosts))

(defun reviewnator-host--naming-remotes (host remotes workspace repo)
  "Return the entries of REMOTES whose URL names WORKSPACE/REPO of HOST.
REMOTES is an alist from a remote name to its URL.  See
`reviewnator-host-remote-names-p'."
  (seq-filter (lambda (remote)
                (reviewnator-host-remote-names-p host (cdr remote) workspace repo))
              remotes))

(defun reviewnator-host-choose-clones (host candidates workspace repo &optional overrides)
  "Return the clones among CANDIDATES that belong to WORKSPACE/REPO of HOST.
CANDIDATES is a list of (DIRECTORY . REMOTES), where REMOTES is an alist
from a remote name to its URL, as `reviewnator-git-remotes' returns.
OVERRIDES is an alist from \"<ws>/<repo>\" to a clone directory, as
`reviewnator-clone-directories'.  When it names WORKSPACE/REPO, return a
list of that one directory.  Otherwise return the directories with a
remote, any remote, whose URL names WORKSPACE/REPO (see
`reviewnator-host-remote-names-p'), in the order of CANDIDATES."
  (if-let* ((override (assoc (concat workspace "/" repo) overrides)))
      (list (cdr override))
    (mapcar #'car
            (seq-filter (lambda (candidate)
                          (reviewnator-host--naming-remotes
                           host (cdr candidate) workspace repo))
                        candidates))))

(defun reviewnator-host-review-remote (host remotes workspace repo)
  "Return the name of the remote that a review of WORKSPACE/REPO fetches from.
REMOTES is an alist from a remote name to its URL, in `git remote'
order.  The remote is the one whose URL names WORKSPACE/REPO of HOST
\(see `reviewnator-host-remote-names-p'); `origin' when several do, else
the first of them.  When none does, as for a clone of
`reviewnator-clone-directories', it is `origin', else the first remote,
else nil."
  (let ((names (mapcar #'car (or (reviewnator-host--naming-remotes host remotes workspace repo)
                                 remotes))))
    (if (member "origin" names) "origin" (car names))))

(defconst reviewnator-host--word-separators "[][[:space:]\"'<>(){}`]+"
  "Regexp of the characters around a link inside a text.")

(defun reviewnator-host-find-link (text)
  "Return the first pull request link inside TEXT, or nil.
TEXT is cut at whitespace, quotes and brackets; the first piece that
`reviewnator-host-read-link' parses, as it is or without the punctuation
that ends a sentence, is the link."
  (seq-some (lambda (piece)
              (seq-find #'reviewnator-host-read-link
                        (list piece (string-trim-right piece "[.,;:!?]+"))))
            (split-string text reviewnator-host--word-separators t)))

(provide 'reviewnator-host)
;;; reviewnator-host.el ends here
