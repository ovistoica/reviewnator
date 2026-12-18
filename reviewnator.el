;;; reviewnator.el --- Review pull requests from agents and peers in a git worktree -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Ovi Stoica

;; Author: Ovi Stoica <ovidiu.stoica1094@gmail.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (magit "4.0.0") (transient "0.7.0"))
;; Keywords: vc, tools
;; URL: https://github.com/ovistoica/reviewnator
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

;; Review a pull request on Bitbucket Cloud or GitHub in a local git
;; worktree, with Magit.  `reviewnator-open' reads the link of a pull
;; request, fetches it into private refs of the local clone, and opens a
;; review worktree next to the clone in which every change of the pull
;; request is unstaged.  The reviewer stages hunks to mark them as
;; reviewed, and explores the code with LSP as in any checkout.  No
;; branch and no remote-tracking ref of the clone moves.
;;
;; The reviewer writes review notes.  In an agent review, the notes go
;; as one batch to the ECA chat of the agent that wrote the pull
;; request.  In a peer review, they are posted to the code host as
;; comments, and the reviewer gives a verdict there.

;;; Code:

(require 'transient)
(require 'reviewnator-git)
(require 'reviewnator-host)
;; The Bitbucket and GitHub adapters: their methods of the generics of
;; `reviewnator-host'.
(require 'reviewnator-bitbucket)
(require 'reviewnator-github)
(require 'reviewnator-notes)
(require 'reviewnator-magit)

(defvar projectile-known-projects)

(defcustom reviewnator-clone-directories nil
  "Alist from \"<workspace>/<repo>\" to the directory of its main clone.
An entry here wins over the search among Projectile's known projects."
  :type '(alist :key-type (string :tag "Workspace/repo")
                :value-type (directory :tag "Clone"))
  :group 'reviewnator)

;;;; Finding the clone

(defun reviewnator--fetch-time-key (clone)
  "Return the last fetch time of CLONE as a float, 0 when it never fetched."
  (if-let* ((time (reviewnator-git-fetch-time clone)))
      (float-time time)
    0))

(defun reviewnator-find-clone (workspace repo &optional host)
  "Return the directory of the main clone of WORKSPACE/REPO on HOST.
HOST is a code host symbol, `bitbucket' when nil.  Use
`reviewnator-clone-directories' when it names the repository.  Else look
among Projectile's known projects for main clones with a remote, any
remote, whose URL names WORKSPACE/REPO.  When several match, ask with
`completing-read', the clone fetched most recently first.  Signal a
`user-error' when none matches."
  (let* ((projects (and (boundp 'projectile-known-projects)
                        (mapcar #'expand-file-name projectile-known-projects)))
         (candidates
          (unless (assoc (concat workspace "/" repo) reviewnator-clone-directories)
            (mapcar (lambda (project) (cons project (reviewnator-git-remotes project)))
                    (seq-filter #'reviewnator-git-main-clone-p projects))))
         (clones (seq-sort-by #'reviewnator--fetch-time-key #'>
                              (reviewnator-host-choose-clones
                               (or host reviewnator-host-default)
                               candidates workspace repo reviewnator-clone-directories))))
    (pcase clones
      ('() (user-error "No local clone of %s/%s among Projectile projects" workspace repo))
      (`(,clone) (file-name-as-directory (expand-file-name clone)))
      (_ (let ((choices (mapcar #'abbreviate-file-name clones)))
           (file-name-as-directory
            (expand-file-name
             (completing-read (format "Clone of %s/%s: " workspace repo)
                              (lambda (string predicate action)
                                (if (eq action 'metadata)
                                    '(metadata (display-sort-function . identity)
                                               (cycle-sort-function . identity))
                                  (complete-with-action action choices string predicate)))
                              nil t nil nil (car choices)))))))))

;;;; Existing reviews

(defun reviewnator-candidate-text (review)
  "Return the text that names REVIEW in the prompt of `reviewnator-open'.
REVIEW is a plist with :id, :title, :repo, :notes (the number of unsent
notes) and :missing (non-nil when the worktree directory is gone), as
`reviewnator-list-reviews' returns.  The text reads
`#14593 · title · kapital · 3 notes', followed by `· worktree missing'
when the worktree is gone."
  (let ((notes (or (plist-get review :notes) 0)))
    (concat (format "#%s · %s · %s · %d %s"
                    (plist-get review :id) (plist-get review :title)
                    (plist-get review :repo) notes (if (= notes 1) "note" "notes"))
            (when (plist-get review :missing) " · worktree missing"))))

(defun reviewnator-main-clones ()
  "Return the main clones that may hold reviews, as directory names.
They are the directories of `reviewnator-clone-directories' and the main
clones among Projectile's known projects, each once."
  (seq-uniq
   (mapcar (lambda (directory) (file-name-as-directory (expand-file-name directory)))
           (seq-filter #'reviewnator-git-main-clone-p
                       (append (mapcar #'cdr reviewnator-clone-directories)
                               (and (boundp 'projectile-known-projects)
                                    projectile-known-projects))))))

(defun reviewnator-list-reviews ()
  "Return the existing reviews of every main clone, as a list of plists.
Each plist has :id, :title, :workspace, :repo and :link from the review's
`reviewnator.eld', and :clone, :worktree, :git-dir, :missing (non-nil when
the worktree directory is gone) and :notes (the number of unsent notes).
Nothing is cached: every call reads the files."
  (mapcan
   (lambda (clone)
     (mapcar (lambda (found)
               (let ((state (plist-get found :state))
                     (git-dir (plist-get found :git-dir)))
                 (list :id (plist-get state :id)
                       :title (plist-get state :title)
                       :workspace (plist-get state :workspace)
                       :repo (plist-get state :repo)
                       :link (plist-get state :link)
                       :clone clone
                       :worktree (plist-get found :worktree)
                       :git-dir git-dir
                       :missing (plist-get found :missing)
                       :notes (reviewnator-notes-unsent-count git-dir))))
             (reviewnator-git-reviews clone)))
   (reviewnator-main-clones)))

(defun reviewnator--find-review (workspace repo id)
  "Return the existing review of pull request ID of WORKSPACE/REPO, or nil."
  (seq-find (lambda (review)
              (and (equal (plist-get review :workspace) workspace)
                   (equal (plist-get review :repo) repo)
                   (equal (plist-get review :id) id)))
            (reviewnator-list-reviews)))

(defun reviewnator--open-existing (review)
  "Show the status buffer of the existing REVIEW as it is.
REVIEW is a plist of `reviewnator-list-reviews'.  Nothing is fetched or
refreshed.  When its worktree directory is gone, offer to restore it
or to finish the review; see `reviewnator--open-missing'."
  (if (plist-get review :missing)
      (reviewnator--open-missing review)
    (reviewnator-magit-show (plist-get review :worktree))
    (message "#%s: the review exists. R in its status buffer refreshes it."
             (plist-get review :id))))

;;;; The prompt

(defvar reviewnator-open-history nil
  "History of the `reviewnator-open' prompt.")

(declare-function markdown-link-url "markdown-mode" ())

(defun reviewnator--link-at-point ()
  "Return the pull request link at point, or nil.
Look at the URL at point, then, in Markdown buffers such as ECA chats,
at the URL of the Markdown link at point.  A link is one that a host of
`reviewnator-hosts' parses."
  (seq-find (lambda (url) (and (stringp url) (reviewnator-host-read-link url)))
            (list (thing-at-point 'url t)
                  (and (derived-mode-p 'markdown-mode)
                       (fboundp 'markdown-link-url)
                       (ignore-errors (markdown-link-url)))
                  (get-text-property (point) 'shr-url))))

(defun reviewnator--link-in-kill-ring ()
  "Return the newest pull request link in the kill ring, or nil.
See `reviewnator-host-find-link'."
  (seq-some (lambda (text) (reviewnator-host-find-link (substring-no-properties text)))
            kill-ring))

(defun reviewnator--read-review ()
  "Ask for an existing review or a pull request link.
Return the review plist of `reviewnator-list-reviews' when one is chosen,
else the text typed.  The default is the pull request link at point, else
the newest one in the kill ring."
  (let* ((choices (mapcar (lambda (review) (cons (reviewnator-candidate-text review) review))
                          (reviewnator-list-reviews)))
         (texts (mapcar #'car choices))
         (default (or (reviewnator--link-at-point) (reviewnator--link-in-kill-ring)))
         (answer (completing-read
                  (format-prompt "Review or pull request link" default)
                  (lambda (string predicate action)
                    (if (eq action 'metadata)
                        '(metadata (display-sort-function . identity)
                                   (cycle-sort-function . identity))
                      (complete-with-action action texts string predicate)))
                  nil nil nil 'reviewnator-open-history default)))
    (or (cdr (assoc answer choices)) answer)))

;;;; Open

(defun reviewnator--git-step-name (args)
  "Return the name of the git step that ran with ARGS, for an error text."
  (if (equal (car args) "fetch")
      "fetch"
    (concat "git " (car args))))

(defun reviewnator--host-error (host id what text)
  "Signal the `user-error' of HOST for pull request ID when WHAT failed with TEXT.
See `reviewnator-host-error-message'."
  (user-error "%s" (reviewnator-host-error-message host id what text)))

(defun reviewnator--read-pull-request (host workspace repo id)
  "Return the facts of pull request ID of WORKSPACE/REPO from the code HOST.
See `reviewnator-host-pull-request'.  A failed request becomes a
`user-error' that names its kind."
  (condition-case err
      (reviewnator-host-pull-request host workspace repo id)
    (reviewnator-host-error
     (reviewnator--host-error host id (concat (reviewnator-host-name host) " request")
                            (plist-get (cdr err) :err)))))

;; Pull requests in a state that is not open, such as merged or closed,
;; are read and fetched too; how is the host's, in
;; `reviewnator-host-fetch-refspecs'.
(defun reviewnator--fetch-facts (host workspace repo id facts)
  "Return FACTS of pull request ID of WORKSPACE/REPO, ready for the fetch.
Add the :fetch-source and :fetch-destination of the code HOST, if any;
see `reviewnator-host-fetch-refspecs'."
  (append (reviewnator-host-fetch-refspecs host workspace repo id facts) facts))

;;;###autoload
(defun reviewnator-open (link &optional flip)
  "Open a new review of the pull request at LINK, or return to one.
LINK is a link, or a review plist of `reviewnator-list-reviews'.
Interactively, choose among the existing reviews of every clone, or type
or paste a link; the default is the link at point, else the newest link
in the kill ring.

A review that exists opens its status buffer as it is, with no fetch.
For a new one, fetch the pull request into private refs of the local
clone and open a review worktree next to the clone, with every change of
the pull request unstaged, in a Magit status buffer.  No branch and no
remote-tracking ref of the clone moves.

A new review is a peer review when someone else than the current user
of the code host wrote the pull request, else an agent review.  For the
current user's own pull request from a fork, ask which kind, Agent
review first.  With a prefix argument FLIP, it is the other kind, with
no question.  FLIP does nothing on a
review that exists; `reviewnator-toggle-kind' changes its kind."
  (interactive (list (reviewnator--read-review) current-prefix-arg))
  (if (consp link)
      (reviewnator--open-existing link)
    (reviewnator--open-link link flip)))

(defun reviewnator--open-link (link &optional flip)
  "Open the review of the pull request at LINK, new or existing.
The host of `reviewnator-hosts' that parses LINK owns it.  FLIP is the
prefix argument of `reviewnator-open'."
  (let* ((parsed (or (reviewnator-host-read-link link)
                     (user-error "Not a %s pull request link: %s"
                                 (mapconcat #'reviewnator-host-name reviewnator-hosts " or ")
                                 (string-trim link))))
         (host (plist-get parsed :host))
         (workspace (plist-get parsed :workspace))
         (repo (plist-get parsed :repo))
         (id (plist-get parsed :id)))
    (if-let* ((review (reviewnator--find-review workspace repo id)))
        (reviewnator--open-existing review)
      (reviewnator--open-new host workspace repo id flip))))

(defun reviewnator--detect-kind (host facts)
  "Return the kind of a new review of the pull request with FACTS on HOST.
It is `peer' when the :author-id of FACTS is not the current user of
HOST (see `reviewnator-host-current-user'), else `agent'.  When the
current user cannot be read, or it or the author is nil or empty,
return `unknown': the caller opens an agent review and says how to
toggle it.  An id is a string (Bitbucket's uuid) or a number (GitHub's
user id)."
  (let ((user (condition-case nil
                  (reviewnator-host-current-user host)
                (reviewnator-host-error nil)))
        (author (plist-get facts :author-id)))
    (cond ((or (member user '(nil "")) (member author '(nil ""))) 'unknown)
          ((equal user author) 'agent)
          (t 'peer))))

(defun reviewnator--read-kind (id)
  "Ask the kind of a new review of pull request ID; return `agent' or `peer'.
Agent review is the default, so that `RET' takes it."
  (if (equal (completing-read (format "Kind of review #%s: " id)
                              '("Agent review" "Peer review") nil t nil nil "Agent review")
             "Peer review")
      'peer
    'agent))

(defun reviewnator--open-new (host workspace repo id &optional flip)
  "Open a new review of pull request ID of WORKSPACE/REPO on the code HOST.
The review stores HOST as :host, and the canonical link of the pull
request (see `reviewnator-host-link'), whatever path, query or fragment
the link typed by the user had.  It stores the kind of
`reviewnator--detect-kind' as :kind, or the other kind when FLIP is
non-nil, and the remote that names the repository as :remote (see
`reviewnator-host-review-remote'); the review fetches from it.  The
current user's own pull request from a fork (:from-fork of its facts)
may be either kind: without FLIP, ask which, see `reviewnator--read-kind'."
  (reviewnator-git-check-version)
  (reviewnator-magit-check-internals)
  (let* ((clone (reviewnator-find-clone workspace repo host))
         (facts (reviewnator--read-pull-request host workspace repo id)))
    (reviewnator-host-check host workspace repo id facts)
    (setq facts (reviewnator--fetch-facts host workspace repo id facts))
    (let* ((detected (reviewnator--detect-kind host facts))
           (kind (let ((kind (if (eq detected 'unknown) 'agent detected)))
                   (cond (flip (reviewnator-git-other-kind kind))
                         ((and (eq detected 'agent) (plist-get facts :from-fork))
                          (reviewnator--read-kind id))
                         (t kind))))
           (hint (and (eq detected 'unknown) (not flip)))
           (state (list :link (reviewnator-host-link host workspace repo id)
                        :host host :kind kind
                        :workspace workspace :repo repo :id id :clone clone
                        :remote (reviewnator-host-review-remote
                                 host (reviewnator-git-remotes clone) workspace repo)
                        :source (plist-get facts :source)
                        :destination (plist-get facts :destination)
                        :title (plist-get facts :title)
                        :author (plist-get facts :author)
                        :description (plist-get facts :description)
                        :state (plist-get facts :state)))
           (worktree
            (condition-case err
                (reviewnator-git-open state (plist-get facts :fetch-source)
                                    (plist-get facts :fetch-destination))
              (reviewnator-git-error
               (reviewnator--host-error host id
                                      (reviewnator--git-step-name (plist-get (cdr err) :args))
                                      (plist-get (cdr err) :err))))))
      (reviewnator-magit-show worktree)
      (message "#%s: review opened in %s%s" id (abbreviate-file-name worktree)
               (if hint ". Type C-c r t if this is a peer review" ""))
      ;; After the message above, so that its text stays in the echo area.
      (reviewnator-check-implementing-worktree worktree))))

;;;; Refresh

(defvar reviewnator-after-refresh-functions nil
  "Functions called after each refresh that did not fail.
Each is called with the review worktree and the result plist of
`reviewnator-git-refresh' (:report, and :up-to-date or :changed and
:removed), before the report is shown.  A function that returns a
string adds it as a line under the report, in the same echo-area
message.  The check of the implementing worktree is here.")

(defun reviewnator--current-review ()
  "Return the review of `default-directory' as (:worktree DIR :git-dir DIR).
See `reviewnator-git-review-worktree'.  Signal a `user-error' outside a
review worktree."
  (or (reviewnator-git-review-worktree)
      (user-error "Not in a review worktree")))

(defun reviewnator--current-worktree ()
  "Return the top directory of the review worktree of `default-directory'.
It is a file name, without a final slash.  Signal a `user-error' when
`default-directory' is not in a review worktree."
  (directory-file-name (plist-get (reviewnator--current-review) :worktree)))

(defun reviewnator--unsaved-buffers (worktree)
  "Return the buffers visiting a file of WORKTREE that have unsaved changes."
  (seq-filter (lambda (buffer)
                (let ((file (buffer-file-name buffer)))
                  (and file
                       (buffer-modified-p buffer)
                       (file-in-directory-p file worktree))))
              (buffer-list)))

(defun reviewnator--discard-local-edits-or-refuse (worktree id)
  "Ask whether to discard the local edits of WORKTREE, review of pull request ID.
On yes, discard them; on no, signal a `user-error' that names the files.
Nothing is asked when there is no local edit.  Step 0 of the refresh,
before the pull request is read again.  When refs of the review are gone,
nothing is checked here: `reviewnator--refresh-or-discard' handles that."
  (unless (reviewnator-git-missing-refs worktree)
    (when-let* ((edits (reviewnator-git-local-edits worktree)))
      (let ((files (string-join edits ", ")))
        (unless (yes-or-no-p (format "#%s: local edits in %s. Discard them and refresh? "
                                     id files))
          (user-error "#%s: refresh refused: local edits in %s" id files))
        (reviewnator-git-discard-local-edits worktree)))))

(defun reviewnator--refresh-or-discard (worktree id facts)
  "Run the git steps of the refresh of WORKTREE with FACTS, for pull request ID.
Local edits are normally asked about before, by
`reviewnator--discard-local-edits-or-refuse'; edits made since are asked
about here the same way.  Return the result of `reviewnator-git-refresh'.
Missing refs of the review signal `reviewnator-git-refresh-failed'."
  (when-let* ((missing (reviewnator-git-missing-refs worktree)))
    (signal 'reviewnator-git-refresh-failed
            (list :error (format "the refs of the review are gone (%s)"
                                 (string-join missing ", ")))))
  (condition-case nil
      (reviewnator-git-refresh worktree facts)
    (reviewnator-git-local-edits
     (reviewnator--discard-local-edits-or-refuse worktree id)
     (reviewnator-git-refresh worktree facts))))

(defun reviewnator--update-buffers (worktree result)
  "Revert the unmodified buffers of the files that the refresh changed.
Kill the unmodified buffers of the files it removed.  WORKTREE is the
review worktree; RESULT the plist of `reviewnator-git-refresh'."
  (let ((removed (plist-get result :removed)))
    (dolist (path (plist-get result :changed))
      (when-let* ((buffer (find-buffer-visiting (expand-file-name path worktree))))
        (unless (buffer-modified-p buffer)
          (if (member path removed)
              (kill-buffer buffer)
            (with-current-buffer buffer
              (revert-buffer t t t))))))))

;;;###autoload
(defun reviewnator-refresh ()
  "Move the review of the current review worktree to the newest version.
Reviewed hunks stay staged and only new changes are unstaged; changes
that came from the destination branch after a rebase appear in neither
list.  A reviewed hunk that the agent changed stays staged, with the new
edit unstaged.  The pull request is read again from its code host, and
a changed destination branch is followed.

Refuse while a buffer of the review worktree has unsaved changes.  On
local edits, offer to discard them.  When the refresh cannot keep the
reviewed hunks, offer a restart.  One message says what changed."
  (interactive)
  (let* ((worktree (reviewnator--current-worktree))
         (_ (reviewnator-check-interrupted worktree))
         (state (reviewnator-git-read-state (reviewnator-git-state-file worktree)))
         (host (reviewnator-host-of state))
         (id (plist-get state :id)))
    (when-let* ((buffers (reviewnator--unsaved-buffers worktree)))
      (user-error "%s" (format "#%s: %s %s unsaved changes. Save or revert %s before a refresh."
                               id (mapconcat #'buffer-name buffers ", ")
                               (if (cdr buffers) "have" "has")
                               (if (cdr buffers) "them" "it"))))
    (reviewnator-git-check-version)
    ;; Step 0 of the spec: both guards come before the code host is asked.
    (reviewnator--discard-local-edits-or-refuse worktree id)
    (let* ((facts (reviewnator--read-pull-request host (plist-get state :workspace)
                                                (plist-get state :repo) id))
           (_ (reviewnator-host-check host (plist-get state :workspace)
                                    (plist-get state :repo) id facts))
           (facts (reviewnator--fetch-facts host (plist-get state :workspace)
                                          (plist-get state :repo) id facts))
           (result
            (condition-case err
                (reviewnator--refresh-or-discard worktree id facts)
              (reviewnator-git-error
               (reviewnator--host-error host id
                                      (reviewnator--git-step-name (plist-get (cdr err) :args))
                                      (plist-get (cdr err) :err)))
              (reviewnator-git-refresh-failed
               (reviewnator--offer-restart worktree id facts (plist-get (cdr err) :error)))))
           (mismatch (plist-get result :mismatch)))
      (reviewnator--update-buffers worktree result)
      (when mismatch
        (setq result (reviewnator--offer-restart worktree id facts
                                               (reviewnator--mismatch-error mismatch)))
        (reviewnator--update-buffers worktree result))
      (let ((lines nil))
        (run-hook-wrapped 'reviewnator-after-refresh-functions
                          (lambda (function)
                            (let ((line (funcall function worktree result)))
                              (when (stringp line) (push line lines)))
                            nil))
        (let ((default-directory (file-name-as-directory worktree)))
          (magit-refresh-all))
        ;; One message, so the lines of the hook do not hide the report.
        (message "%s" (string-join (cons (plist-get result :report) (nreverse lines))
                                   "\n"))))))

;;;; Review notes

(defun reviewnator--reviewed-commit (review)
  "Return the reviewed commit of REVIEW, a plist of `reviewnator--current-review'.
It is `refs/reviewnator/<id>/tip'.  Return nil when it cannot be read."
  (reviewnator--review-ref review
                         (reviewnator-git-read-state
                          (reviewnator-git-state-file-in (plist-get review :git-dir)))
                         "tip"))

(defun reviewnator--note-source ()
  "Return (ORIGIN . DATA) for a note on point or region in this buffer.
See `reviewnator-notes-location'."
  (if (derived-mode-p 'magit-mode)
      (reviewnator-magit-note-source)
    (reviewnator--source-note-source (plist-get (reviewnator--current-review) :worktree))))

(defun reviewnator--note-label (note)
  "Return NOTE as `<id>  <place>  <first line of the instruction>'."
  (format "%d  %s  %s" (plist-get note :id) (reviewnator-notes-place note)
          (car (split-string (plist-get note :instruction) "\n"))))

(defun reviewnator--choose-note (review)
  "Return the note at point in REVIEW, or ask for one among the unsent notes.
REVIEW is a plist of `reviewnator--current-review'.  The note at point is
the note section at point in the status buffer, sent or not, or the
unsent note shown under the code at point in a source file (see
`reviewnator--source-note-at-point').  Signal a `user-error' when nothing
is at point and the review has no unsent note."
  (let* ((git-dir (plist-get review :git-dir))
         (id (if (derived-mode-p 'magit-mode)
                 (reviewnator-magit-note-at-point)
               (reviewnator--source-note-at-point git-dir))))
    (or (and id (reviewnator-notes-get git-dir id))
        (let ((choices (mapcar (lambda (note) (cons (reviewnator--note-label note) note))
                               (reviewnator-notes-unsent (reviewnator-notes-read git-dir)))))
          (unless choices
            (user-error "This review has no notes"))
          (cdr (assoc (completing-read "Note: " choices nil t) choices))))))

(defun reviewnator--note-shown-text (note)
  "Return what the compose buffer of NOTE shows under its place, or nil.
It is the code of a note on lines, or the quote of a Description note.
NOTE may be a location of `reviewnator-notes-location' with its :code."
  (or (plist-get note :code) (reviewnator-notes-quote note)))

;;;###autoload
(defun reviewnator-note-new (&optional general)
  "Write a review note on the hunk, the file heading or the region at point.
The note points at the hunk's new-side lines, the selected lines, or the
whole file.  In a source file of the review worktree it points at the
lines of the region, or at the current line.  A selection of only
removed lines, and a deleted file, give a note on the old side.

In the review status buffer, on the description it is a Description
note, which quotes the selected Markdown, or the lines around point;
anywhere else without a file or a hunk it is a General note, about the
pull request as a whole.  With GENERAL (\\[universal-argument]), it is a General
note anywhere, and an active region stays as it is.

Type the instruction for the agent in the compose buffer that opens."
  (interactive "P")
  (let* ((review (reviewnator--current-review))
         (_ (reviewnator-check-interrupted (plist-get review :worktree)))
         (worktree (plist-get review :worktree))
         (git-dir (plist-get review :git-dir))
         (source (if general (list 'general) (reviewnator--note-source)))
         (location (reviewnator-notes-location (car source) (cdr source)))
         (code (reviewnator-notes-code worktree location))
         (commit (reviewnator--reviewed-commit review)))
    (unless general
      (deactivate-mark))
    (reviewnator-notes-compose
     (reviewnator-notes-place location)
     (reviewnator--note-shown-text (append (list :code code) location))
     nil
     (lambda (instruction)
       (let ((note (reviewnator-notes-add
                    git-dir
                    (append (reviewnator-git-plist-remove location :diff)
                            (list :code code
                                  :diff (plist-get location :diff)
                                  :instruction instruction
                                  :commit commit
                                  :created (format-time-string "%FT%T%:z"))))))
         (reviewnator-magit-refresh-status worktree)
         (message "Note %d on %s saved" (plist-get note :id) (reviewnator-notes-place note)))))))

(defun reviewnator-note-new-general ()
  "Write a General note: a review note about the pull request as a whole.
It has no place, such as a note on the title.  It works from the
review status buffer and from a source file of the review worktree."
  (interactive)
  (reviewnator-note-new t))

(defun reviewnator--location-at-point ()
  "Return the place on a file at point for a note, or nil.
It is the location of `reviewnator-notes-location' for a hunk, a region,
a file heading or a source line at point.  Nil where a note would be a
General or Description note, or cannot be written."
  (when-let* ((location (condition-case nil
                            (let ((source (reviewnator--note-source)))
                              (reviewnator-notes-location (car source) (cdr source)))
                          (user-error nil))))
    (and (reviewnator-notes-on-file-p location) location)))

(defun reviewnator--refuse-posted (note)
  "Signal a `user-error' when NOTE was posted to a code host.
A posted comment is edited on the code host; reopening it would post it
twice."
  (when (reviewnator-notes-posted-p note)
    (user-error "Posted to %s: edit it there"
                (reviewnator-host-name (plist-get (plist-get note :sent) :target)))))

(defun reviewnator-note-edit ()
  "Edit the instruction of the review note at point, or of a chosen note.
Saving the edit of a sent note reopens it: the next batch holds it
again, carried to the reviewed commit.  Cancelling leaves it sent.  A
note posted to the code host is refused: edit it there.

For an Outdated note, chosen with point on a hunk, a file heading or a
source line, offer to place it again there, as a new note would be
placed.  Saving then clears its outdated state; without that, it stays
outdated."
  (interactive)
  (let* ((review (reviewnator--current-review))
         (_ (reviewnator-check-interrupted (plist-get review :worktree)))
         (note (reviewnator--choose-note review))
         (_ (reviewnator--refuse-posted note))
         (id (plist-get note :id))
         (location (and (plist-get note :outdated)
                        (reviewnator--location-at-point)))
         (placed (and location
                      (y-or-n-p "Place note again at point? ")
                      (reviewnator-notes-placed-again
                       note location
                       (reviewnator-notes-code (plist-get review :worktree) location)
                       (reviewnator--reviewed-commit review)))))
    (when placed
      (deactivate-mark))
    (reviewnator-notes-compose
     (reviewnator-notes-place (or placed note)) (reviewnator--note-shown-text (or placed note))
     (plist-get note :instruction)
     (lambda (instruction)
       (let ((stored (or (reviewnator-notes-get (plist-get review :git-dir) id)
                         (user-error "Note %d was deleted meanwhile" id))))
         (reviewnator-notes-replace (plist-get review :git-dir)
                                  (let ((edited (reviewnator-notes-reopened
                                                 (plist-put (if placed
                                                                (reviewnator-notes-placed-again
                                                                 stored placed
                                                                 (plist-get placed :code)
                                                                 (plist-get placed :commit))
                                                              (copy-sequence stored))
                                                            :instruction instruction))))
                                    (if (plist-get stored :sent)
                                        (reviewnator-notes-carry-reopened
                                         (plist-get review :git-dir) edited)
                                      edited)))
         (reviewnator-magit-refresh-status (plist-get review :worktree))
         (message (if (plist-get stored :sent) "Note %d edited and reopened" "Note %d edited")
                  id))))))

(defun reviewnator-note-delete ()
  "Delete the review note at point, or a chosen note, after confirmation."
  (interactive)
  (let* ((review (reviewnator--current-review))
         (_ (reviewnator-check-interrupted (plist-get review :worktree)))
         (note (reviewnator--choose-note review)))
    (when (y-or-n-p (format "Delete note %d on %s? "
                            (plist-get note :id) (reviewnator-notes-place note)))
      (reviewnator-notes-delete (plist-get review :git-dir) (plist-get note :id))
      (reviewnator-magit-refresh-status (plist-get review :worktree))
      (message "Note %d deleted" (plist-get note :id)))))

(defun reviewnator-note-visit ()
  "Visit the place of the review note at point, or of a chosen note.
A note on the new side visits the file of the review worktree.  A note
on the old side visits the file in `HEAD', the merge-base, read-only.
A General note visits the header of the review status buffer, a
Description note its quote in the description there.  A note posted to
the code host opens its comment with `browse-url'."
  (interactive)
  (let* ((review (reviewnator--current-review))
         (_ (reviewnator-check-interrupted (plist-get review :worktree)))
         (note (reviewnator--choose-note review))
         (lines (plist-get note :lines))
         (worktree (plist-get review :worktree))
         (default-directory worktree)
         (link (plist-get (plist-get note :sent) :comment-link)))
    (pcase (reviewnator-notes-kind note)
      ((guard link) (browse-url link))
      ('general (reviewnator-magit-visit-header worktree))
      ('description (reviewnator-magit-visit-description worktree (plist-get note :quote)))
      (_
       (if (eq (plist-get note :side) 'old)
           (magit-find-file "HEAD" (plist-get note :file))
         (find-file (expand-file-name (plist-get note :file))))
       (when lines
         (goto-char (point-min))
         (forward-line (1- (car lines))))))))

;;;; Reopening sent notes

(defun reviewnator--choose-sent-note (review)
  "Return the sent note at point in REVIEW, or ask for one among the sent notes.
REVIEW is a plist of `reviewnator--current-review'.  Signal a `user-error'
when the note at point is not sent, or when no note was sent."
  (let* ((git-dir (plist-get review :git-dir))
         (id (and (derived-mode-p 'magit-mode) (reviewnator-magit-note-at-point)))
         (note (and id (reviewnator-notes-get git-dir id))))
    (cond
     ((and note (plist-get note :sent)) note)
     (note (user-error "Note %d is not sent" id))
     (t (let ((choices (mapcan (lambda (batch)
                                 (mapcar (lambda (note)
                                           (cons (reviewnator--note-label note) note))
                                         (plist-get batch :notes)))
                               (reviewnator-notes-sent-batches
                                (reviewnator-notes-read git-dir)))))
          (unless choices
            (user-error "This review has no sent notes"))
          (cdr (assoc (completing-read "Reopen note: " choices nil t) choices)))))))

(defun reviewnator-note-reopen ()
  "Reopen the sent review note at point, or a chosen sent note, unedited.
The note loses its sent mark, so the next batch holds it again, and is
carried to the reviewed commit, so it may become outdated.  A note
posted to the code host is refused: edit it there."
  (interactive)
  (let* ((review (reviewnator--current-review))
         (_ (reviewnator-check-interrupted (plist-get review :worktree)))
         (note (reviewnator--choose-sent-note review))
         (_ (reviewnator--refuse-posted note))
         (id (plist-get note :id)))
    (reviewnator-notes-reopen (plist-get review :git-dir) id)
    (reviewnator-magit-refresh-status (plist-get review :worktree))
    (message "Note %d reopened" id)))

;;;; Undo, interrupted refresh and restart

(defun reviewnator--refuse-unsaved (worktree id action)
  "Signal a `user-error' when a buffer of WORKTREE has unsaved changes.
ID is the pull request; ACTION names what is refused, as `an undo'."
  (when-let* ((buffers (reviewnator--unsaved-buffers worktree)))
    (user-error "%s" (format "#%s: %s %s unsaved changes. Save or revert %s before %s."
                             id (mapconcat #'buffer-name buffers ", ")
                             (if (cdr buffers) "have" "has")
                             (if (cdr buffers) "them" "it")
                             action))))

(defun reviewnator--redraw (worktree)
  "Redraw the Magit buffers of WORKTREE."
  (let ((default-directory (file-name-as-directory worktree)))
    (magit-refresh-all)))

(defun reviewnator--mismatch-error (files)
  "Return the error text of a final check of a refresh that found FILES."
  (format "the files differ from the new tip (%s), a bug; see %s"
          (string-join files ", ") reviewnator-git-log-buffer))

(defun reviewnator--offer-restart (worktree id facts error)
  "Offer the restart of the review in WORKTREE after its refresh failed.
ID is the pull request, FACTS its facts read again (or nil), ERROR the
text that says what failed.  On yes, restart (see `reviewnator-git-restart')
and return its result; on no, signal a `user-error' with ERROR."
  (unless (yes-or-no-p (format (concat "Refresh of #%s failed: %s. Restart the review? "
                                       "All hunks become unstaged; review notes are kept. ")
                               id error))
    (user-error "Refresh of #%s failed: %s" id error))
  (condition-case err
      (reviewnator-git-restart worktree facts)
    (reviewnator-git-error
     (reviewnator--host-error (reviewnator-host-of (reviewnator-git-read-state
                                                (reviewnator-git-state-file worktree)))
                            id (reviewnator--git-step-name (plist-get (cdr err) :args))
                            (plist-get (cdr err) :err)))))

(defun reviewnator--complete-interrupted (worktree id)
  "Complete the interrupted refresh of WORKTREE, for pull request ID.
Steps 5 to 8 run again from the marker.  When the final check finds a
mismatch, offer the restart.  Return the result plist."
  (let ((result (reviewnator-git-refresh-apply worktree)))
    (reviewnator--update-buffers worktree result)
    (when-let* ((mismatch (plist-get result :mismatch)))
      (setq result (reviewnator--offer-restart worktree id nil
                                             (reviewnator--mismatch-error mismatch)))
      (reviewnator--update-buffers worktree result))
    result))

(defun reviewnator-check-interrupted (worktree &optional no-redraw)
  "Offer to complete or undo the interrupted refresh of WORKTREE, if any.
A refresh is interrupted when `reviewnator.eld' still has
`:refresh-in-progress'.  Every `C-c r' command calls this first, and so
does the creation of the review status buffer.  \"Complete it\", the
default, runs steps 5 to 8 again from the recorded values; \"Undo it\"
restores the state before the refresh, as `reviewnator-undo-refresh'.
Unless NO-REDRAW, the Magit buffers of WORKTREE are redrawn after.
Return non-nil when there was an interrupted refresh."
  (let* ((state (reviewnator-git-read-state (reviewnator-git-state-file worktree)))
         (id (plist-get state :id)))
    (when (plist-get state :refresh-in-progress)
      (let ((choice (completing-read
                     (concat (format "The last refresh of #%s was interrupted. " id)
                             (format-prompt "Complete it or undo it" "Complete it"))
                     '("Complete it" "Undo it") nil t nil nil "Complete it")))
        (reviewnator--refuse-unsaved worktree id "the interrupted refresh goes on")
        (if (equal choice "Undo it")
            (progn
              (reviewnator--update-buffers worktree (reviewnator-git-undo-refresh worktree))
              (message "#%s: the interrupted refresh is undone" id))
          (message "%s" (plist-get (reviewnator--complete-interrupted worktree id) :report)))
        (unless no-redraw
          (reviewnator--redraw worktree))
        t))))

(defun reviewnator--status-check-interrupted ()
  "Offer to complete or undo an interrupted refresh in a new review status buffer.
On `reviewnator-status-mode-hook', so it runs when
`reviewnator-status-maybe-enable' turns the mode on, before the first
redraw.  An error or a quit is shown as a message, so the buffer still
opens; the offer comes again next time."
  (when (bound-and-true-p reviewnator-status-mode)
    (condition-case err
        (reviewnator-check-interrupted (plist-get (reviewnator--current-review) :worktree) t)
      ((error quit) (message "%s" (error-message-string err))))))

;; Not on `magit-status-mode-hook': the config loads reviewnator from that
;; hook for the first status buffer of a session, and a function added to
;; a hook while it runs is not called in that run.  The mode hook runs
;; after the load, from `reviewnator-status-maybe-enable'.
(add-hook 'reviewnator-status-mode-hook #'reviewnator--status-check-interrupted)

;;;; Background check

(defcustom reviewnator-background-check t
  "Whether to ask the code host about the pull request of a new review buffer.
When non-nil, each time a review status buffer is created the pull
request is read in the background, and one echo-area line says when it
has new commits or was merged or closed."
  :type 'boolean
  :group 'reviewnator)

(defun reviewnator-background-check-text (id reviewed facts error &optional host)
  "Return the echo-area line of the background check, or nil.
ID is the pull request, REVIEWED the full SHA of the reviewed commit.
FACTS and ERROR are what `reviewnator-host-pull-request' passes its
callback: the facts of the pull request and nil, or nil and an error
plist.  HOST is the code host, `bitbucket' when nil.  Nil means there
is nothing to say: the pull request is open and its source commit is
the reviewed commit."
  (let ((host (or host reviewnator-host-default)))
    (if error
        (format "#%s: could not reach %s" id (reviewnator-host-name host))
      (let* ((state (plist-get facts :state))
             (hash (plist-get facts :source-hash))
             (newer (not (and (stringp hash) (stringp reviewed)
                              (string-prefix-p hash reviewed))))
             (name (plist-get facts :closed-by)))
        (if (memq state reviewnator-host-closed-states)
            (concat (format "#%s was %s" id (reviewnator-host-state-name host state))
                    (when name (format " by %s" name))
                    "."
                    (when newer " Type R for its final version, C-c r f to finish."))
          (when newer
            (format "#%s has new commits. Type R to refresh." id)))))))

(defun reviewnator--background-check (worktree)
  "Ask the code host in the background about the pull request of WORKTREE.
When the answer comes, show the line of
`reviewnator-background-check-text', if any.  Nothing is refreshed or
finished.  Return the process, or nil when nothing was asked."
  (let* ((state (reviewnator-git-read-state (reviewnator-git-state-file worktree)))
         (host (reviewnator-host-of state))
         (id (plist-get state :id))
         (reviewed (reviewnator--review-ref (list :worktree worktree) state "tip"))
         (report (lambda (facts error)
                   (when-let* ((text (reviewnator-background-check-text
                                      id reviewed facts error host)))
                     (message "%s" text)))))
    (when reviewed
      (condition-case err
          (reviewnator-host-pull-request host (plist-get state :workspace)
                                       (plist-get state :repo) id report)
        (error (funcall report nil (list :kind 'other :err (error-message-string err)))
               nil)))))

(defun reviewnator--status-background-check ()
  "Run the background check when a review status buffer is created.
On `magit-post-create-buffer-hook', which runs once per new buffer,
after its first redraw, and not on `g'.  An error is shown as a message,
so the buffer still opens."
  (when (and reviewnator-background-check
             (derived-mode-p 'magit-status-mode)
             (bound-and-true-p reviewnator-status-mode))
    (condition-case err
        (reviewnator--background-check (plist-get (reviewnator--current-review) :worktree))
      (error (message "%s" (error-message-string err))))))

;; A hook that runs after `magit-status-mode-hook', so reviewnator is loaded
;; by then even for the first status buffer of a session.
(add-hook 'magit-post-create-buffer-hook #'reviewnator--status-background-check)

;;;###autoload
(defun reviewnator-undo-refresh ()
  "Put the review of the current review worktree back to before its last refresh.
The files, the index (the reviewed hunks), the reviewed commit, the
merge-base and the destination branch go back.  One level only.  Review
notes are not touched.  Ask first; refuse on unsaved buffers and local
edits of the review worktree."
  (interactive)
  (let* ((worktree (reviewnator--current-worktree))
         (state (reviewnator-git-read-state (reviewnator-git-state-file worktree)))
         (id (plist-get state :id)))
    (unless (reviewnator-check-interrupted worktree)
      (unless (reviewnator-git-undo-point-p worktree)
        (user-error "#%s: there is no refresh to undo" id))
      (reviewnator--refuse-unsaved worktree id "an undo")
      (when (yes-or-no-p (format "#%s: undo the last refresh? " id))
        (let ((result (condition-case err
                          (reviewnator-git-undo-refresh worktree)
                        (reviewnator-git-local-edits
                         (user-error "#%s: undo refused: local edits in %s"
                                     id (string-join (plist-get (cdr err) :files) ", "))))))
          (reviewnator--update-buffers worktree result)
          (reviewnator--redraw worktree)
          (message "#%s: the last refresh is undone" id))))))

;;;; Submit

(defun reviewnator--review-ref (review state name)
  "Return the commit of the private ref NAME of REVIEW, or nil.
REVIEW is a plist of `reviewnator--current-review', STATE its
`reviewnator.eld'."
  (reviewnator-git-string-or-nil (plist-get review :worktree) "rev-parse" "--verify"
                               (concat (reviewnator-git-ref (plist-get state :id) name)
                                       "^{commit}")))

(defun reviewnator--unsent-batch (review)
  "Return the batch of the unsent notes of REVIEW, as (:text TEXT :ids IDS).
REVIEW is a plist of `reviewnator--current-review'.  TEXT is the batch
text of `reviewnator-notes-batch-text'; IDS are the note ids in batch
order, for `reviewnator-notes-mark-sent'.  Signal a `user-error' when
there is no unsent note."
  (let* ((git-dir (plist-get review :git-dir))
         (notes (reviewnator-notes-batch-sort
                 (reviewnator-notes-unsent (reviewnator-notes-read git-dir)))))
    (unless notes
      (user-error "No unsent review notes"))
    (let ((state (reviewnator-git-read-state
                  (reviewnator-git-state-file-in git-dir))))
      (list :text (reviewnator-notes-batch-text
                   (list :id (plist-get state :id)
                         :title (plist-get state :title)
                         :link (plist-get state :link)
                         :source (plist-get state :source)
                         :commit (reviewnator--review-ref review state "tip")
                         :merge-base (reviewnator--review-ref review state "base"))
                   notes)
            :ids (mapcar (lambda (note) (plist-get note :id)) notes)))))

(defun reviewnator--copy-batch (review batch)
  "Put the text of BATCH in the kill ring and mark its notes as sent.
BATCH is a plist of `reviewnator--unsent-batch' for REVIEW.  The notes get the
target `copied'.  Return the batch number."
  (kill-new (plist-get batch :text))
  (let ((number (reviewnator-notes-mark-sent (plist-get review :git-dir)
                                           (plist-get batch :ids) 'copied "copied")))
    (reviewnator-magit-refresh-status (plist-get review :worktree))
    (message "Batch %d copied as Markdown: %d %s" number (length (plist-get batch :ids))
             (if (cdr (plist-get batch :ids)) "notes" "note"))
    number))

;;;; Posting

;; In a peer review, the unsent notes are posted to the code host, one
;; comment per note.  `reviewnator-post-batch' is the whole flow: the
;; guards, the choice and the posting.

(defconst reviewnator-post-choices
  '(("Post as drafts" . drafts)
    ("Post and publish now" . published)
    ("Copy as Markdown" . copy))
  "The choices of a submit in a peer review, with their :post-mode.")

(defun reviewnator-post-default (state)
  "Return the default choice of a submit in the review whose state is STATE.
STATE is `reviewnator.eld'.  It is the choice of its :post-mode, the last
choice made in the review, else `Post as drafts'."
  (or (car (rassq (plist-get state :post-mode) reviewnator-post-choices))
      (caar reviewnator-post-choices)))

(defun reviewnator--post-check-current (review state)
  "Signal a `user-error' when the pull request of REVIEW has newer commits.
STATE is its `reviewnator.eld'.  The pull request is read through the
code host; its source commit must be the reviewed commit."
  (let* ((host (reviewnator-host-of state))
         (id (plist-get state :id))
         (facts (reviewnator--read-pull-request host (plist-get state :workspace)
                                              (plist-get state :repo) id))
         (hash (plist-get facts :source-hash))
         (reviewed (reviewnator--review-ref review state "tip")))
    (unless (and (stringp hash) (stringp reviewed) (string-prefix-p hash reviewed))
      ;; The text ends with a period, so it goes through "%s".
      (user-error "%s" (format "#%s has new commits on %s. Type R to refresh, then submit."
                               id (reviewnator-host-name host))))))

(defun reviewnator--post-check-no-drafts (review state)
  "Signal a `user-error' when draft comments wait and block publishing.
REVIEW is a plist of `reviewnator--current-review', STATE its
`reviewnator.eld'.  Only a host with :drafts-block-publishing (see
`reviewnator-host-capabilities') refuses a published comment while the
reviewer's drafts wait; publishing them with the verdict `Comment' is
the way out."
  (let ((host (reviewnator-host-of state)))
    (when (plist-get (reviewnator-host-capabilities host) :drafts-block-publishing)
      (let ((waiting (reviewnator--waiting-drafts
                      host state
                      (plist-get (reviewnator-notes-read (plist-get review :git-dir)) :notes))))
        (when (> waiting 0)
          ;; The text ends with a period, so it goes through "%s".
          (user-error "%s" (format (concat "#%s has %s waiting on %s. Post as drafts,"
                                           " or publish them with C-c r V, Comment.")
                                   (plist-get state :id) (reviewnator--drafts-text waiting)
                                   (reviewnator-host-name host))))))))

(defun reviewnator--post-choose (review state)
  "Ask how to submit the notes of REVIEW, and store the answer as :post-mode.
STATE is its `reviewnator.eld'.  Return `drafts', `published' or `copy'."
  (let* ((default (reviewnator-post-default state))
         (answer (completing-read
                  (format-prompt "Post the notes of #%s" default (plist-get state :id))
                  (mapcar #'car reviewnator-post-choices) nil t nil nil default))
         (mode (cdr (assoc answer reviewnator-post-choices)))
         (file (reviewnator-git-state-file-in (plist-get review :git-dir))))
    (reviewnator-git-write-state file (plist-put (reviewnator-git-read-state file)
                                               :post-mode mode))
    mode))

(defun reviewnator--post-error-text (err)
  "Return the first line of the error ERR of a failed post."
  (or (and (memq 'reviewnator-host-error (get (car err) 'error-conditions))
           (car (split-string (or (plist-get (cdr err) :err) "") "\n" t "[ \t]+")))
      (error-message-string err)))

(defun reviewnator--post-file-changed-p (review state note)
  "Return non-nil when the pull request of REVIEW still changes NOTE's file.
STATE is its `reviewnator.eld'.  Only an Outdated note asks git; another
note gives t.  See `reviewnator-notes-file-changed-p'."
  (or (not (plist-get note :outdated))
      (let ((base (reviewnator--review-ref review state "base"))
            (tip (reviewnator--review-ref review state "tip")))
        (and base tip
             (reviewnator-notes-file-changed-p (plist-get review :worktree) base tip
                                             (plist-get note :file))))))

(defun reviewnator--post-hunks (review state note)
  "Return the hunks of the pull request of REVIEW in NOTE's file.
STATE is its `reviewnator.eld'.  Only a note on lines that is not
outdated asks git; another note gives nil.  See
`reviewnator-notes-diff-hunks'."
  (when (and (reviewnator-notes-on-file-p note)
             (plist-get note :lines)
             (not (plist-get note :outdated)))
    (let ((base (reviewnator--review-ref review state "base"))
          (tip (reviewnator--review-ref review state "tip")))
      (and base tip
           (reviewnator-notes-diff-hunks (plist-get review :worktree) base tip note)))))

(defun reviewnator--post-notes (review state notes drafts)
  "Post NOTES of REVIEW as comments on its code host, one at a time.
STATE is its `reviewnator.eld'.  NOTES are in batch order.  DRAFTS non-nil
asks for draft comments.  Each note is marked sent as soon as its
comment lands; all share one new batch number.  On the first failure,
stop and signal a `user-error' that names the note; the rest stay
unsent.  When drafts were asked for and the host published some
comments at once, show a warning that names them.  Return the batch
number."
  (let* ((git-dir (plist-get review :git-dir))
         (host (reviewnator-host-of state))
         (name (reviewnator-host-name host))
         (id (plist-get state :id))
         (mode-text (if drafts "drafts" "published"))
         (title (format "%s (%s)" name mode-text))
         (stamp (format-time-string "%FT%T%:z"))
         (commit (reviewnator--review-ref review state "tip"))
         (total (length notes))
         (number 0)
         batch published failure)
    (while (and notes (not failure))
      (let* ((note (pop notes))
             (comment (reviewnator-notes-comment
                       note (reviewnator--post-file-changed-p review state note)
                       (reviewnator--post-hunks review state note))))
        (cl-incf number)
        (condition-case err
            (let ((answer (reviewnator-host-post-comment
                           host (plist-get state :workspace) (plist-get state :repo) id
                           commit (plist-get comment :place) (plist-get comment :body)
                           drafts)))
              (unless batch
                (setq batch (reviewnator-notes-next-batch git-dir)))
              (reviewnator-notes-mark-one-sent
               git-dir (plist-get note :id)
               (list :batch batch :number number :time stamp :target host
                     :target-title title :comment-id (plist-get answer :id)
                     :comment-link (plist-get answer :link)
                     :pending (plist-get answer :pending)))
              (when (and drafts (not (plist-get answer :pending)))
                (push (format "note %d (%s)" number (reviewnator-notes-place note))
                      published)))
          (error (setq failure (list number note err))))))
    (reviewnator-magit-refresh-status (plist-get review :worktree))
    (when published
      (display-warning
       'reviewnator
       (format "#%s: %s published %d %s at once, though drafts were asked for: %s. %s"
               id name (length published) (if (cdr published) "comments" "comment")
               (string-join (nreverse published) ", ") "The author sees them.")
       :warning))
    (when failure
      (pcase-let ((`(,position ,note ,err) failure))
        (user-error "%s" (format "#%s: note %d (%s) not posted: %s. %d of %d posted."
                                 id position (reviewnator-notes-place note)
                                 (reviewnator--post-error-text err) (1- position) total))))
    (message "Batch %d posted to %s as %s: %d %s" batch name mode-text total
             (if (= total 1) "comment" "comments"))
    batch))

(defun reviewnator-post-batch (review)
  "Post the unsent notes of the peer REVIEW to its code host.
REVIEW is a plist of `reviewnator--current-review'.  Refuse when no note
is unsent, and when the pull request has commits newer than the
reviewed commit.  Then ask: post as drafts, post and publish now, or
copy as Markdown; the default is the last choice of the review.  Post
one comment per note, in batch order (see `reviewnator--post-notes').

Return (:mode MODE :batch N): MODE is `drafts', `published' or `copy',
N the batch number.  A refusal and a failed post signal a `user-error',
so a caller such as the finish stops there."
  (let* ((git-dir (plist-get review :git-dir))
         (state (reviewnator-git-read-state (reviewnator-git-state-file-in git-dir)))
         (notes (reviewnator-notes-batch-sort
                 (reviewnator-notes-unsent (reviewnator-notes-read git-dir)))))
    (unless notes
      (user-error "No unsent review notes"))
    (reviewnator--post-check-current review state)
    (let ((mode (reviewnator--post-choose review state)))
      (when (eq mode 'published)
        (reviewnator--post-check-no-drafts review state))
      (list :mode mode
            :batch (if (eq mode 'copy)
                       (reviewnator--copy-batch review (reviewnator--unsent-batch review))
                     (reviewnator--post-notes review state notes (eq mode 'drafts)))))))

;;;###autoload
(defun reviewnator-submit ()
  "Send the unsent review notes of this review as one batch.
In a peer review, post them to the code host, one comment per note;
see `reviewnator-post-batch'.

In an agent review, send them to the target chat.
The batch opens in ECA's compose buffer of the target chat, after the
chat's draft; `eca-chat-compose-send' there sends it and its notes
become sent notes, `eca-chat-compose-cancel' gives the draft back and
leaves them unsent.  The
first time, or when the target chat is closed, choose the chat from a
list of every ECA chat; `Copy as Markdown', its last entry, puts the
batch in the kill ring instead.  Without a running ECA session, or an
ECA that cannot tell when the batch went out, the batch is copied at
once.  The next batch holds only notes written or reopened after it."
  (interactive)
  (let ((review (reviewnator--current-review)))
    (reviewnator-check-interrupted (plist-get review :worktree))
    (if (reviewnator--peer-review-p review)
        (reviewnator-post-batch review)
      (reviewnator--submit-to-chat review))))

(defun reviewnator--submit-to-chat (review)
  "Send the unsent notes of the agent REVIEW as one batch to its target chat.
See `reviewnator-submit'."
  (let* ((batch (reviewnator--unsent-batch review))
         (records (and (reviewnator-magit-eca-available-p t)
                       (reviewnator--chat-records review)))
         (target (plist-get (reviewnator--chat-state review) :target-chat))
         (record (or (and target
                          (seq-find (lambda (record) (equal (plist-get record :id) target))
                                    records))
                     (and records (reviewnator--choose-chat review records t)))))
    (if (or (null record) (eq record 'copy))
        (reviewnator--copy-batch review batch)
      (reviewnator--attach review record)
      (reviewnator--send-to-chat review batch record))))

;;;; Target chat

;; A chat record is a plist (:id :title :text :status :session :time
;; :owner :buffer).  :session names the ECA session, :time orders the
;; chats (larger is newer), :owner is non-nil for the chats of the
;; session that owns the clone.  `reviewnator-magit-eca-chats' collects
;; them; the functions here never read ECA.

(defun reviewnator-chat-match-p (record key link &optional host)
  "Return non-nil when the chat RECORD belongs to the pull request.
That is when its title contains the Jira KEY of the source branch and
its text contains the pull request LINK.  A nil KEY never matches.
LINK and the links in the text are compared by their canonical part on
the code HOST of the review (see `reviewnator-host-link'), such as
`https://bitbucket.org/<ws>/<repo>/pull-requests/<id>': a path, a query
or a fragment after the id does not matter, another id does.  HOST is
`bitbucket' when nil."
  (when-let* ((key key)
              (link link)
              (host (or host reviewnator-host-default))
              (parsed (reviewnator-host-parse-link host link))
              (canonical (reviewnator-host-link host
                                              (plist-get parsed :workspace)
                                              (plist-get parsed :repo)
                                              (plist-get parsed :id))))
    (and (string-search key (plist-get record :title))
         (string-match-p (concat (regexp-quote canonical) "\\(?:[^0-9]\\|\\'\\)")
                         (plist-get record :text))
         t)))

(defun reviewnator-chat-order (records target key link &optional host)
  "Return the chat RECORDS in the order of the chat list.
First the chat whose id is TARGET, then the chats that match KEY and
LINK on HOST (see `reviewnator-chat-match-p'), then the other chats of the
session that owns the clone, then the rest.  The newest chat comes
first within a group."
  (let ((groups (make-vector 4 nil)))
    (dolist (record records)
      (let ((group (cond ((and target (equal (plist-get record :id) target)) 0)
                         ((reviewnator-chat-match-p record key link host) 1)
                         ((plist-get record :owner) 2)
                         (t 3))))
        (push record (aref groups group))))
    (seq-mapcat (lambda (group)
                  (sort (nreverse group)
                        (lambda (a b) (> (plist-get a :time) (plist-get b :time)))))
                groups)))

(defconst reviewnator-chat-copy-entry "Copy as Markdown"
  "The entry of the chat list that copies the batch instead.")

(defun reviewnator-chat-choices (records target key link copy &optional host)
  "Return the chat list as an alist of (TEXT . RECORD).
RECORDS are ordered by `reviewnator-chat-order' with TARGET, KEY, LINK
and HOST.  TEXT reads `title · session · status'; a text that repeats gets
` · <chat id>'.  When COPY is non-nil, the last entry is
\(\"Copy as Markdown\" . copy)."
  (let (seen choices)
    (dolist (record (reviewnator-chat-order records target key link host))
      (let ((text (format "%s · %s · %s" (plist-get record :title)
                          (plist-get record :session) (plist-get record :status))))
        (when (member text seen)
          (setq text (format "%s · %s" text (plist-get record :id))))
        (push text seen)
        (push (cons text record) choices)))
    (nreverse (if copy (cons (cons reviewnator-chat-copy-entry 'copy) choices) choices))))

(defun reviewnator--chat-state (review)
  "Return `reviewnator.eld' of REVIEW, a plist of `reviewnator--current-review'."
  (reviewnator-git-read-state
   (reviewnator-git-state-file-in (plist-get review :git-dir))))

(defun reviewnator--chat-records (review)
  "Return the records of the open ECA chats for REVIEW.
See `reviewnator-magit-eca-chats'; the session that owns the review's
clone is marked."
  (reviewnator-magit-eca-chats (plist-get (reviewnator--chat-state review) :clone)))

(defun reviewnator--choose-chat (review records copy)
  "Ask for the target chat of REVIEW among the chat RECORDS.
The list is ordered by `reviewnator-chat-order', its first entry is the
default.  With COPY the last entry is `Copy as Markdown'.  Return the
chosen record, or `copy'."
  (let* ((state (reviewnator--chat-state review))
         (source (plist-get state :source))
         (choices (reviewnator-chat-choices records (plist-get state :target-chat)
                                          (and source (reviewnator-git-jira-key source))
                                          (plist-get state :link) copy
                                          (reviewnator-host-of state)))
         (default (caar choices))
         (table (lambda (string predicate action)
                  (if (eq action 'metadata)
                      '(metadata (display-sort-function . identity)
                                 (cycle-sort-function . identity))
                    (complete-with-action action choices string predicate))))
         (answer (completing-read
                  (format-prompt (if copy "Send the notes of #%s to" "Attach #%s to the chat")
                                 default (plist-get state :id))
                  table nil t nil nil default)))
    (cdr (assoc answer choices))))

(defun reviewnator--attach (review record)
  "Make the chat of RECORD the target chat of REVIEW.
Write its id and title as :target-chat and :target-chat-title in
`reviewnator.eld'."
  (let ((file (reviewnator-git-state-file-in (plist-get review :git-dir))))
    (reviewnator-git-write-state
     file (thread-first (copy-sequence (reviewnator-git-read-state file))
                        (plist-put :target-chat (plist-get record :id))
                        (plist-put :target-chat-title (plist-get record :title))))))

(defun reviewnator--send-to-chat (review batch record)
  "Open ECA's compose buffer of the chat of RECORD with BATCH of REVIEW.
When the compose buffer sends, exactly the notes of BATCH, by id, are
marked sent with the chat as target.  A cancel marks nothing, and edits
in the compose buffer never change the stored notes."
  (let ((git-dir (plist-get review :git-dir))
        (worktree (plist-get review :worktree))
        (ids (plist-get batch :ids)))
    (reviewnator-magit-eca-compose
     (plist-get record :buffer) (plist-get batch :text)
     (lambda (id title)
       (let ((number (reviewnator-notes-mark-sent git-dir ids id title)))
         (reviewnator-magit-refresh-status worktree)
         (message "Batch %d sent to %s: %d %s" number title (length ids)
                  (if (cdr ids) "notes" "note")))))))

;;;###autoload
(defun reviewnator-attach-chat ()
  "Attach this review to an ECA chat, which becomes its target chat.
Choose the chat from the same list as `reviewnator-submit'.  Nothing is
sent; the next submit goes to that chat while it is open.  A peer
review has no chat: it refuses."
  (interactive)
  (let ((review (reviewnator--current-review)))
    (reviewnator--refuse-in-peer-review review)
    (reviewnator-check-interrupted (plist-get review :worktree))
    (let ((records (reviewnator--chat-records review)))
      (unless records
        (user-error "No ECA chat is open"))
      (let ((record (reviewnator--choose-chat review records nil)))
        (reviewnator--attach review record)
        (message "#%s is attached to the chat %s"
                 (plist-get (reviewnator--chat-state review) :id)
                 (plist-get record :title))))))

;;;; The kind of a review

(defun reviewnator--peer-review-p (review)
  "Return non-nil when REVIEW is a peer review.
REVIEW is a plist of `reviewnator--current-review'.  See
`reviewnator-git-peer-review-p'."
  (reviewnator-git-peer-review-p (reviewnator--chat-state review)))

(defun reviewnator--refuse-in-peer-review (review)
  "Signal a `user-error' when REVIEW is a peer review.
REVIEW is a plist of `reviewnator--current-review'.  The commands about
agents, such as `reviewnator-attach-chat', call it first."
  (when (reviewnator--peer-review-p review)
    (user-error "Not in a peer review")))

(defun reviewnator-agent-review-p ()
  "Return non-nil when `default-directory' is not in a peer review.
That is in an agent review, or outside a review worktree.  It is the
`:if' of the agent-only suffixes of `reviewnator-menu'."
  (not (reviewnator-peer-review-p)))

(defun reviewnator-peer-review-p ()
  "Return non-nil when `default-directory' is in a peer review.
It is the `:if' of the peer-only suffixes of `reviewnator-menu'."
  (when-let* ((review (reviewnator-git-review-worktree)))
    (reviewnator--peer-review-p review)))

;;;###autoload
(defun reviewnator-toggle-kind ()
  "Toggle this review between an agent review and a peer review.
It writes :kind in `reviewnator.eld' and redraws the status buffer.
Nothing else changes: unsent notes stay unsent, sent notes keep their
marks and the target chat stays stored, so toggling back loses nothing."
  (interactive)
  (let* ((review (reviewnator--current-review))
         (file (reviewnator-git-state-file-in (plist-get review :git-dir)))
         (state (reviewnator-git-read-state file))
         (kind (reviewnator-git-other-kind (reviewnator-git-kind state))))
    (reviewnator-git-write-state file (plist-put state :kind kind))
    (reviewnator-magit-refresh-status (plist-get review :worktree))
    (message "#%s: kind is now %s" (plist-get state :id) (reviewnator-git-kind-name kind))))

;;;; Menu

;;;###autoload (autoload 'reviewnator-menu "reviewnator" nil t)
(transient-define-prefix reviewnator-menu ()
  "Act on the review of the current review worktree.
`C-c r' opens it in the review status buffer.  Each command adds its
suffix to the Notes or the Review group."
  [["Notes"
    ("n" "New note" reviewnator-note-new)
    ("N" "New general note" reviewnator-note-new-general)
    ("e" "Edit note" reviewnator-note-edit)
    ("k" "Delete note" reviewnator-note-delete)
    ("v" "Visit note" reviewnator-note-visit)]
   ["Review"
    ("g" "Refresh" reviewnator-refresh)
    ("u" "Undo the last refresh" reviewnator-undo-refresh)
    ("o" "Open a review" reviewnator-open)]])

;; The Review group ends as g u t i a s V o f, the order of the spec.
(transient-append-suffix 'reviewnator-menu "u" '("s" "Submit notes" reviewnator-submit))

(transient-insert-suffix 'reviewnator-menu "s"
  '("a" "Attach to a chat" reviewnator-attach-chat :if reviewnator-agent-review-p))

(transient-append-suffix 'reviewnator-menu "u"
  '("t" "Toggle agent or peer review" reviewnator-toggle-kind))

(transient-append-suffix 'reviewnator-menu "v" '("r" "Reopen sent note" reviewnator-note-reopen))

;;;; Verdict

;; In a peer review, the reviewer gives one of the code host's verdicts
;; (`reviewnator-host-verdicts') from Emacs, such as approve, request
;; changes, comment or close.  `reviewnator-verdict-flow' is the flow
;; from the waiting drafts on, which the finish of a peer review reuses;
;; `reviewnator-verdict' adds the refusals.

(defun reviewnator-verdict-choices (verdicts)
  "Return the choices of a verdict among VERDICTS, as (LABEL . SYMBOL).
VERDICTS is the list of `reviewnator-host-verdicts'; `No verdict', with
the symbol `none', comes last.  This function is pure."
  (append (mapcar (lambda (verdict)
                    (cons (plist-get verdict :label) (plist-get verdict :verdict)))
                  verdicts)
          '(("No verdict" . none))))

(defun reviewnator-verdict--find (verdicts verdict)
  "Return the plist of VERDICT among VERDICTS of `reviewnator-host-verdicts'."
  (seq-find (lambda (plist) (eq (plist-get plist :verdict) verdict)) verdicts))

(defun reviewnator-verdict-report (verdicts verdict)
  "Return the report of VERDICT among VERDICTS, the text after `#N '.
VERDICTS is the list of `reviewnator-host-verdicts'.  This function is
pure."
  (plist-get (reviewnator-verdict--find verdicts verdict) :report))

(defconst reviewnator-verdict-draft-choices
  '(("Open the pull request in the browser" . browser)
    ("Give the verdict from Emacs anyway" . emacs)
    ("No verdict" . none))
  "The choices when draft comments wait, the first is the default.")

(defun reviewnator-verdict-default (notes)
  "Return the default choice of a verdict on a review with NOTES.
NOTES is a list of notes.  It is `Request changes' when one of them
was posted to the code host (see `reviewnator-notes-posted-p'), else
`Approve'.  This function is pure."
  (if (seq-some #'reviewnator-notes-posted-p notes) "Request changes" "Approve"))

(defun reviewnator-verdict-waiting-drafts (notes &optional host-count)
  "Return the number of draft comments of the review that still wait.
HOST-COUNT is the count of `reviewnator-host-waiting-drafts'; when it is
non-nil, it is the number.  Otherwise count the NOTES posted as draft
comments that still wait: a list of notes, where a waiting draft has
:pending in its :sent mark.  This function is pure."
  (or host-count
      (seq-count (lambda (note) (plist-get (plist-get note :sent) :pending)) notes)))

(defun reviewnator--waiting-drafts (host state notes)
  "Return the number of draft comments that wait on HOST.
STATE is the review's `reviewnator.eld', NOTES its notes.  Ask HOST
first; see `reviewnator-verdict-waiting-drafts'.  A failed request is a
`user-error' with the host's message; see `reviewnator-host-error-message'."
  (let ((id (plist-get state :id)))
    (reviewnator-verdict-waiting-drafts
     notes (condition-case err
               (reviewnator-host-waiting-drafts host (plist-get state :workspace)
                                              (plist-get state :repo) id)
             (reviewnator-host-error
              (reviewnator--host-error host id (concat (reviewnator-host-name host) " request")
                                     (plist-get (cdr err) :err)))))))

(defun reviewnator--drafts-text (count)
  "Return \"COUNT draft comments\", singular for one."
  (format "%d draft %s" count (if (= count 1) "comment" "comments")))

(defun reviewnator--verdict-drafts-choice (host count)
  "Ask what to do about COUNT draft comments that wait on HOST.
Return `browser', `emacs' or `none'."
  (let* ((default (caar reviewnator-verdict-draft-choices))
         (text (format "%d draft %s waiting. %s publishes them only with %s"
                       count (if (= count 1) "comment is" "comments are")
                       (reviewnator-host-name host) "Finish review in the browser."))
         (answer (completing-read
                  (concat text " " (format-prompt "What now" default))
                  (mapcar #'car reviewnator-verdict-draft-choices) nil t nil nil default)))
    (cdr (assoc answer reviewnator-verdict-draft-choices))))

(defun reviewnator--verdict-give (host state commit verdict)
  "Give VERDICT on the pull request of the review whose state is STATE.
HOST is its code host, COMMIT the reviewed commit.  A failed call is a
`user-error' with the host's message; see
`reviewnator-host-error-message'."
  (let ((id (plist-get state :id)))
    (condition-case err
        (reviewnator-host-verdict host (plist-get state :workspace) (plist-get state :repo)
                                id commit verdict)
      (reviewnator-host-error
       (reviewnator--host-error host id "verdict" (plist-get (cdr err) :err))))
    (message "#%s %s" id (reviewnator-verdict-report (reviewnator-host-verdicts host) verdict))))

(defun reviewnator-verdict-flow (review)
  "Ask for the verdict on the pull request of REVIEW and give it.
REVIEW is a plist with :git-dir, as `reviewnator--current-review' gives;
its worktree may be gone.  The caller has checked that it is a peer
review of an open pull request.

The draft comments that wait are counted by the code host when it can
tell, else from the notes' sent marks; see
`reviewnator-verdict-waiting-drafts'.  When some wait and the host does
not publish them with a verdict (see `reviewnator-host-capabilities'),
first offer the browser, where the reviewer publishes them and gives
the verdict, the verdict from Emacs anyway, or no verdict.  Then ask
for one of the host's verdicts (see `reviewnator-host-verdicts') or no
verdict; see `reviewnator-verdict-default'.  A verdict with a :confirm
question asks a second time.  `Comment' with no waiting draft is a
`user-error'.  After a verdict other than `close' on a host that
publishes drafts with it, the notes' drafts are marked published.  No
verdict while drafts wait says that they stay visible only to the
reviewer.

Return the outcome: the verdict symbol when that verdict was given,
`browser' when the browser was opened instead, or `none' when no
verdict was given.  A failed call to the code host signals a
`user-error', so a caller such as the finish stops there."
  (let* ((git-dir (plist-get review :git-dir))
         (state (reviewnator-git-read-state (reviewnator-git-state-file-in git-dir)))
         (host (reviewnator-host-of state))
         (notes (plist-get (reviewnator-notes-read git-dir) :notes))
         (waiting (reviewnator--waiting-drafts host state notes))
         (publishes (plist-get (reviewnator-host-capabilities host) :publish-drafts))
         (step (if (and (> waiting 0) (not publishes))
                   (reviewnator--verdict-drafts-choice host waiting)
                 'emacs))
         (outcome (reviewnator--verdict-choose host state notes waiting step
                                             (lambda ()
                                               ;; The refs are shared, so the clone
                                               ;; reads them when the worktree is gone.
                                               (reviewnator--reviewed-commit
                                                (if (file-directory-p
                                                     (or (plist-get review :worktree) ""))
                                                    review
                                                  (list :git-dir git-dir
                                                        :worktree (plist-get state :clone))))))))
    (when (and publishes (not (memq outcome '(none browser close))))
      (reviewnator-notes-mark-drafts-published git-dir))
    (when (and (eq outcome 'none) (> waiting 0))
      (message "%s %s visible only to you" (reviewnator--drafts-text waiting)
               (if (= waiting 1) "stays" "stay")))
    outcome))

(defun reviewnator--verdict-choose (host state notes waiting step commit-fn)
  "Go on with the verdict on the pull request of STATE after the drafts STEP.
HOST is its code host, NOTES the review's notes, WAITING the number of
waiting draft comments.  STEP is `browser', `none' or `emacs', the
answer of `reviewnator--verdict-drafts-choice'.  COMMIT-FN is a thunk, a
function of no argument that returns the reviewed commit; it is called
only when a verdict is given.  Return the outcome of
`reviewnator-verdict-flow'."
  (let ((id (plist-get state :id)))
    (pcase step
      ('browser
       (browse-url (reviewnator-host-link host (plist-get state :workspace)
                                        (plist-get state :repo) id))
       (message "#%s: give the verdict with Finish review in the browser" id)
       'browser)
      ('none
       (message "#%s: no verdict" id)
       'none)
      (_
       (let* ((verdicts (reviewnator-host-verdicts host))
              (choices (reviewnator-verdict-choices verdicts))
              (default (reviewnator-verdict-default notes))
              (answer (completing-read (format-prompt "Verdict on #%s" default id)
                                       (mapcar #'car choices) nil t nil nil default))
              (verdict (cdr (assoc answer choices)))
              (confirm (plist-get (reviewnator-verdict--find verdicts verdict) :confirm)))
         (when (and (eq verdict 'comment) (zerop waiting))
           (user-error "No draft comments to publish"))
         (cond ((or (eq verdict 'none)
                    (and confirm (not (yes-or-no-p (format confirm id)))))
                (message "#%s: no verdict" id)
                'none)
               (t
                (reviewnator--verdict-give host state (funcall commit-fn) verdict)
                verdict)))))))

;;;###autoload
(defun reviewnator-verdict ()
  "Give one of the code host's verdicts on the pull request of this review.
Such as approve, request changes, comment or close.  Only in a peer
review, and only for an open pull request: a merged or closed one has
no verdict.  On a code host that publishes draft comments with a
verdict, such as GitHub, the verdict publishes them; on one that does
not, such as Bitbucket, offer the browser first when they wait.  See
`reviewnator-verdict-flow'."
  (interactive)
  (let* ((review (reviewnator--current-review))
         (state (reviewnator--chat-state review)))
    (unless (reviewnator-git-peer-review-p state)
      (user-error "Verdicts are for peer reviews"))
    (when (memq (plist-get state :state) reviewnator-host-closed-states)
      (user-error "#%s is %s: no verdict" (plist-get state :id)
                  (reviewnator-host-state-name (reviewnator-host-of state)
                                             (plist-get state :state))))
    (reviewnator-check-interrupted (plist-get review :worktree))
    (reviewnator-verdict-flow review)))

(transient-append-suffix 'reviewnator-menu "s"
  '("V" "Give the verdict" reviewnator-verdict :if reviewnator-peer-review-p))

;;;; Source buffers and the implementing worktree

(defun reviewnator--implementing-candidates (worktree)
  "Return the implementing worktrees of the review WORKTREE, as directories.
See `reviewnator-git-implementing-worktrees'."
  (reviewnator-git-implementing-worktrees
   (reviewnator-git-string worktree "worktree" "list" "--porcelain")
   (plist-get (reviewnator-git-read-state (reviewnator-git-state-file worktree)) :source)))

(defun reviewnator--implementing-worktree (worktree)
  "Return the implementing worktree of the review WORKTREE, as a directory.
When several worktrees match by Jira key, ask which.  Signal a
`user-error' when there is none."
  (let ((candidates (reviewnator--implementing-candidates worktree)))
    (file-name-as-directory
     (pcase candidates
       ('() (user-error "No implementing worktree for %s"
                        (plist-get (reviewnator-git-read-state
                                    (reviewnator-git-state-file worktree))
                                   :source)))
       (`(,only) only)
       (_ (completing-read "Implementing worktree: "
                           (mapcar #'abbreviate-file-name candidates) nil t))))))

(defun reviewnator--implementing-place (worktree)
  "Return (FILE . LINE) at point in the review WORKTREE.
In a source buffer FILE is its path in WORKTREE and LINE the line at
point; in the status buffer see `reviewnator-magit-file-at-point'.  Signal
a `user-error' elsewhere."
  (cond
   ((derived-mode-p 'magit-mode)
    (or (reviewnator-magit-file-at-point)
        (user-error "Put point on a file or a hunk")))
   (buffer-file-name
    (cons (file-relative-name buffer-file-name worktree) (line-number-at-pos)))
   (t (user-error "Visit a file of the review worktree, or a hunk of its status buffer"))))

(defun reviewnator-visit-implementing-file ()
  "Visit the same code in the implementing worktree.
From a source buffer of the review worktree, a hunk or a file section of
the review status buffer, visit the same file in the worktree that has
the source branch checked out, at the line that matches after the
agent's commits and uncommitted edits there.  A line that was removed
there maps to the nearest line.  It only visits.  A peer review has no
implementing worktree: it refuses."
  (interactive)
  (let* ((worktree (file-name-as-directory (reviewnator--current-worktree)))
         (_ (reviewnator--refuse-in-peer-review (reviewnator--current-review)))
         (_ (reviewnator-check-interrupted worktree))
         (place (reviewnator--implementing-place worktree))
         (file (car place))
         (implementing (reviewnator--implementing-worktree worktree))
         (target (expand-file-name file implementing)))
    (unless (file-exists-p target)
      (user-error "%s is not in the implementing worktree %s"
                  file (abbreviate-file-name implementing)))
    (let ((line (and (cdr place)
                     (reviewnator-magit-implementing-line
                      implementing file (cdr place)
                      (or (reviewnator--reviewed-commit
                           (list :worktree worktree :git-dir (reviewnator-git-dir worktree)))
                          (user-error "The reviewed commit of this review is missing"))))))
      (find-file target)
      (when line
        (goto-char (point-min))
        (forward-line (1- line))))))

(transient-insert-suffix 'reviewnator-menu "a"
  '("i" "Visit in the implementing worktree" reviewnator-visit-implementing-file
    :if reviewnator-agent-review-p))

(defun reviewnator-implementing-text (host ahead dirty)
  "Return what to tell about the implementing worktree, or nil.
HOST is the code host of the review, named with `reviewnator-host-name'.
AHEAD is the number of its commits after the reviewed commit; DIRTY is
non-nil when it has uncommitted changes to tracked files."
  (let* ((name (reviewnator-host-name host))
         (parts (delq nil
                      (list (and (> ahead 0)
                                 (format (concat "The implementing worktree is %d %s ahead "
                                                 "of %s. This review shows %s.")
                                         ahead (if (= ahead 1) "commit" "commits") name name))
                            (and dirty "The implementing worktree has uncommitted changes.")))))
    (and parts (string-join parts " "))))

(defun reviewnator-implementing-check-text (worktree &rest _)
  "Return what to tell about the implementing worktree of the review WORKTREE.
The text of `reviewnator-implementing-text', or nil.  Only for an open
pull request of an agent review, and only when exactly one implementing
worktree matches: the check never asks.  A peer review has no
implementing worktree.  Nothing is fetched.  The rest of the arguments
are ignored, so this function is on `reviewnator-after-refresh-functions',
which shows the text under the refresh report."
  (let ((state (reviewnator-git-read-state (reviewnator-git-state-file worktree))))
    (when (and (eq (plist-get state :state) 'open)
               (not (reviewnator-git-peer-review-p state)))
      (pcase (reviewnator--implementing-candidates worktree)
        (`(,implementing)
         (when-let* ((commit (reviewnator--reviewed-commit
                              (list :worktree worktree :git-dir (reviewnator-git-dir worktree))))
                     (found (reviewnator-git-implementing-state implementing commit)))
           (reviewnator-implementing-text (reviewnator-host-of state)
                                        (plist-get found :ahead)
                                        (plist-get found :dirty))))))))

(defun reviewnator-check-implementing-worktree (worktree)
  "Tell when the implementing worktree of the review WORKTREE is ahead or dirty.
The text of `reviewnator-implementing-check-text' goes to the echo area;
it is information only."
  (when-let* ((text (reviewnator-implementing-check-text worktree)))
    (message "%s" text)))

(add-hook 'reviewnator-after-refresh-functions #'reviewnator-implementing-check-text)

(defun reviewnator-source-self-insert (n &optional char)
  "Tell where to edit instead of inserting into a read-only review buffer.
When the buffer is writable, insert CHAR N times as `self-insert-command'
does.  Otherwise signal a `user-error' that points to `C-c r i', or to a
review note in a peer review or when the pull request has no
implementing worktree."
  (interactive (list (prefix-numeric-value current-prefix-arg) last-command-event))
  (if (not buffer-read-only)
      (progn
        (setq this-command #'self-insert-command)
        (self-insert-command n char))
    (user-error "%s" (if (and (not (reviewnator-peer-review-p))
                              (reviewnator--implementing-candidates
                               (reviewnator--current-worktree)))
                         "Read-only. Type C-c r i to visit the implementing worktree"
                       "Read-only: review worktree. Write a review note instead."))))

(defvar-keymap reviewnator-source-mode-map
  :doc "Keys of a source buffer of a review worktree."
  "<remap> <self-insert-command>" #'reviewnator-source-self-insert
  "C-c r" #'reviewnator-menu)

(defun reviewnator--source-read-only ()
  "Make the current buffer read-only with `read-only-mode', never `view-mode'."
  (let ((view-read-only nil))
    (read-only-mode 1)))

(define-minor-mode reviewnator-source-mode
  "Source buffer of a review worktree: read-only, so the review cannot change.
Typing a character points to `C-c r i', which visits the same code in
the implementing worktree.  Other edit commands keep the plain \"Buffer
is read-only\".  A revert keeps the buffer read-only.

Editor services of review buffers go on `reviewnator-source-mode-hook'.

\\{reviewnator-source-mode-map}"
  :lighter " Review"
  (if reviewnator-source-mode
      (progn
        (reviewnator--source-read-only)
        ;; A revert that keeps the modes, as a refresh and `auto-revert-mode'
        ;; do, makes a writable file's buffer writable again.
        (add-hook 'after-revert-hook #'reviewnator--source-read-only nil t))
    (remove-hook 'after-revert-hook #'reviewnator--source-read-only t)
    (let ((view-read-only nil))
      (read-only-mode -1))))

;;;###autoload
(defun reviewnator-source-maybe-enable ()
  "Turn on `reviewnator-source-mode' when this file is in a review worktree.
This is on `find-file-hook' at depth -50, so it runs before entries at
the default depth, such as clj-refactor's `cljr--add-ns-if-blank-clj-file',
which would otherwise insert an `ns' form into an empty new `.clj' file."
  (when (and buffer-file-name
             (reviewnator-git-review-worktree-root (file-name-directory buffer-file-name)))
    (reviewnator-source-mode 1)))

(add-hook 'find-file-hook #'reviewnator-source-maybe-enable -50)

;;;; Editor services in a review worktree

;; LSP, CIDER and ECA are optional: each call into them is behind a
;; `featurep' check.  Setting their variables needs none.
(defvar cider-mode)
(defvar eca-find-root-for-buffer-function)
(declare-function cider-mode "cider-mode" (&optional arg))
(declare-function lsp-session "lsp-mode" ())
(declare-function lsp-session-folders "lsp-mode" (session))
(declare-function lsp-f-canonical "lsp-mode" (file-name))
(declare-function lsp-workspace-folders-add "lsp-mode" (project-root))
(declare-function lsp-workspace-folders-remove "lsp-mode" (project-root))

;; LSP root (open check 6).  lsp-mode asks "not part of any project" for a
;; file outside the folders of its session (`lsp-auto-guess-root' is nil
;; in the config).  The package adds the review worktree to the session
;; with the public `lsp-workspace-folders-add' before `lsp' runs, so
;; `lsp-find-session-folder' finds it and nothing asks.  It touches no
;; other folder.  "Before" needs an early hook: the config starts `lsp'
;; from a major-mode hook or from `hack-local-variables-hook', both before
;; `find-file-hook' (where `reviewnator-source-mode' turns on).  So the root
;; is added from `change-major-mode-after-body-hook', which runs before
;; the mode hooks.  When lsp-mode is not loaded yet, the root waits on
;; `after-load-functions' until it is: `lsp' loads lsp-mode before it asks
;; for the root.  A buffer-local `lsp-auto-guess-root' was not used: it
;; guesses through Projectile or project.el, which could pick another
;; directory, and it is set too late from `find-file-hook' anyway.
;; `lsp-workspace-folders-add' writes the session to `lsp-session-file';
;; finish removes the folder with `lsp-workspace-folders-remove', which
;; writes it again without it.

(defvar reviewnator--lsp-pending-roots nil
  "Review worktrees visited before lsp-mode was loaded.
They go into the LSP session when it loads (`reviewnator--lsp-after-load').")

(defun reviewnator--lsp-add-root (root)
  "Add the review worktree ROOT to the LSP session, unless it is there.
lsp-mode must be loaded."
  (let ((folder (lsp-f-canonical root)))
    (unless (member folder (lsp-session-folders (lsp-session)))
      (lsp-workspace-folders-add folder))))

(defun reviewnator--lsp-after-load (_file)
  "Add the pending review worktrees to the LSP session once lsp-mode is loaded.
On `after-load-functions' while roots wait; it removes itself then.
A review finished in the meantime is skipped."
  (when (featurep 'lsp-mode)
    (remove-hook 'after-load-functions #'reviewnator--lsp-after-load)
    (let ((roots reviewnator--lsp-pending-roots))
      (setq reviewnator--lsp-pending-roots nil)
      (dolist (root roots)
        (when (reviewnator-git-review-worktree-root root)
          (reviewnator--lsp-add-root root))))))

;;;###autoload
(defun reviewnator-prepare-editor-services ()
  "Prepare editor services for this file when it is in a review worktree.
Add the review worktree to the LSP session, so `lsp' starts with it as
root and does not ask.  This is on `change-major-mode-after-body-hook',
which runs before the major-mode hooks that start `lsp'.  When lsp-mode
is not loaded yet, the review worktree goes into the session when it
loads.  Other buffers are left alone."
  (when-let* ((file buffer-file-name)
              (root (reviewnator-git-review-worktree-root (file-name-directory file))))
    (if (featurep 'lsp-mode)
        (reviewnator--lsp-add-root root)
      (unless (member root reviewnator--lsp-pending-roots)
        (push root reviewnator--lsp-pending-roots))
      (add-hook 'after-load-functions #'reviewnator--lsp-after-load))))

(add-hook 'change-major-mode-after-body-hook #'reviewnator-prepare-editor-services)

(defun reviewnator--lsp-remove-root (worktree)
  "Remove WORKTREE, and every folder in it, from the LSP session.
lsp-mode then writes `lsp-session-file' without them.  On
`reviewnator-finish-functions'.  When lsp-mode is installed but not loaded,
it is loaded: the session file of an earlier Emacs session may hold the
folder.  WORKTREE may be gone, so names are compared."
  (when (or (featurep 'lsp-mode) (require 'lsp-mode nil t))
    (let ((prefix (file-name-as-directory (file-truename worktree))))
      (dolist (folder (lsp-session-folders (lsp-session)))
        (when (string-prefix-p prefix (file-name-as-directory (file-truename folder)))
          (lsp-workspace-folders-remove folder))))))

(add-hook 'reviewnator-finish-functions #'reviewnator--lsp-remove-root)

;; ECA root (open check 7), read in eca-emacs (`elpa/eca', 7b1eda8).
;; Every folder that a session gains goes through
;; `eca--session-add-workspace-folder' (the only place that grows
;; `eca--session-workspace-folders' after `eca-create-session').  Its
;; callers: `eca-session''s `merged' worktree fallback, which runs only
;; when no session has the root of `eca-find-root-for-buffer-function' as
;; a folder; `eca-chat-add-workspace-root' (the user picks a folder); and
;; `eca--session-sync-workspace-folders' at `eca-restart' (folders the
;; session had).  Completion (`eca-completion.el'), contexts
;; (`eca-chat-context.el': a review file becomes a file context, with an
;; absolute path, not a folder) and `eca-chat-compose' (it calls
;; `eca-session' in the current buffer, then uses the target chat's
;; session) all reach sessions through `eca-session' only.  `eca' with no
;; session creates one for the root function's answer: the main clone.
;; So the buffer-local root function below keeps the review worktree out,
;; with no internal.  A remaining way in is a session whose folders hold
;; no folder equal to the main clone: the `merged' fallback then adds the
;; main clone, still not the review worktree.  Finish removes the review
;; worktree from any session anyway (`reviewnator-magit-eca-remove-folder').

(defvar-local reviewnator--eca-root nil
  "The main clone of the review of this buffer: the root ECA gets for it.")

(defun reviewnator-eca-root ()
  "Return the root ECA uses for this review buffer: the main clone.
It is the buffer-local `eca-find-root-for-buffer-function' of review
buffers, so `eca-session' finds the session that owns the main clone and
never adds the review worktree as a workspace folder."
  (or reviewnator--eca-root default-directory))

(defun reviewnator--eca-use-clone (git-dir)
  "Make ECA see the main clone of the review GIT-DIR as this buffer's root."
  (when-let* ((clone (plist-get (reviewnator-git-read-state
                                 (reviewnator-git-state-file-in git-dir))
                                :clone)))
    (setq-local reviewnator--eca-root clone)
    (setq-local eca-find-root-for-buffer-function #'reviewnator-eca-root)))

(defun reviewnator--cider-off ()
  "Turn `cider-mode' off in a source buffer of a review worktree.
Also on the buffer-local `cider-mode-hook' there: connecting a REPL turns
`cider-mode' on in every Clojure buffer.  No REPL is linked to a review
worktree; the REPL is in the implementing worktree."
  (when (and (featurep 'cider-mode)
             (bound-and-true-p cider-mode)
             (bound-and-true-p reviewnator-source-mode))
    (cider-mode -1)))

(defun reviewnator--editor-services-setup ()
  "Set up CIDER and ECA for a source buffer of a review worktree.
Turn `cider-mode' off and keep it off, and make ECA see the main clone
as root (`reviewnator-eca-root').  Undo both when `reviewnator-source-mode'
turns off.  On `reviewnator-source-mode-hook'.  LSP is prepared earlier,
by `reviewnator-prepare-editor-services'.  `diff-hl', `envrc' and `mise'
need nothing."
  (if reviewnator-source-mode
      (progn
        (reviewnator--cider-off)
        (add-hook 'cider-mode-hook #'reviewnator--cider-off nil t)
        (when-let* ((git-dir (reviewnator--source-buffer-git-dir)))
          (reviewnator--eca-use-clone git-dir)))
    (remove-hook 'cider-mode-hook #'reviewnator--cider-off t)
    (kill-local-variable 'eca-find-root-for-buffer-function)
    (kill-local-variable 'reviewnator--eca-root)))

(add-hook 'reviewnator-source-mode-hook #'reviewnator--editor-services-setup)

(defun reviewnator--status-eca-root ()
  "Make ECA see the main clone as root in the review status buffer.
On `reviewnator-status-mode-hook', which runs on every setup of the buffer."
  (when-let* (((bound-and-true-p reviewnator-status-mode))
              (git-dir (plist-get (reviewnator-git-review-worktree) :git-dir)))
    (reviewnator--eca-use-clone git-dir)))

(add-hook 'reviewnator-status-mode-hook #'reviewnator--status-eca-root)

(add-hook 'reviewnator-finish-functions #'reviewnator-magit-eca-remove-folder)

;;;; Finish

(defvar reviewnator-finish-functions nil
  "Functions called when a review is finished, to clean up editor sessions.
Each is called with the review worktree directory, after git removed it
and before the buffers of it are killed.  The removal of the folder from
the LSP session and from an ECA session belongs here.  An error in one
of them is shown as a message and does not stop the finish.")

(defconst reviewnator--finish-choices
  '("Submit first" "Copy as Markdown, then finish" "Discard and finish" "Cancel")
  "What the finish offers when unsent review notes remain.")

(defun reviewnator--worktree-buffers (worktree)
  "Return the buffers that visit a file of WORKTREE or have it as directory.
Magit buffers of WORKTREE are among them.  WORKTREE may be gone already,
so names are compared, not files (`file-in-directory-p' needs both)."
  (let ((prefix (file-name-as-directory (file-truename worktree))))
    (seq-filter (lambda (buffer)
                  (with-current-buffer buffer
                    (seq-some (lambda (file)
                                (and file (string-prefix-p prefix (file-truename file))))
                              (list buffer-file-name
                                    (file-name-as-directory default-directory)))))
                (buffer-list))))

(defun reviewnator--kill-worktree-buffers (worktree)
  "Kill every buffer of WORKTREE, without a question.
Its files are gone, so unsaved changes and processes go with them."
  (let ((kill-buffer-query-functions nil))
    (dolist (buffer (reviewnator--worktree-buffers worktree))
      (with-current-buffer buffer
        (set-buffer-modified-p nil))
      (kill-buffer buffer))))

(defun reviewnator--run-finish-function (function worktree)
  "Call FUNCTION of `reviewnator-finish-functions' with WORKTREE.
An error is shown as a message, so the next functions still run.
Return nil, so that `run-hook-wrapped' goes on."
  (condition-case err
      (funcall function worktree)
    (error (message "reviewnator-finish-functions: %s" (error-message-string err))))
  nil)

(defun reviewnator--finish-unsent-choice (id count missing peer)
  "Ask what to do with the COUNT unsent notes of review ID before a finish.
MISSING is non-nil when the worktree directory is gone: submit then
needs the worktree, so it is not offered, and the default is Cancel.
PEER is non-nil in a peer review: its first entry is `Post first'
instead of `Submit first'.  Return the chosen entry."
  (let* ((all (if peer
                  (cons "Post first" (cdr reviewnator--finish-choices))
                reviewnator--finish-choices))
         (choices (if missing (cdr all) all))
         (default (if missing "Cancel" (car choices))))
    (completing-read (concat (format "#%s has %d unsent review %s. " id count
                                     (if (= count 1) "note" "notes"))
                             (format-prompt "What first" default))
                     choices nil t nil nil default)))

(defun reviewnator-finish-review (review)
  "Finish REVIEW: remove its worktree, its private refs and its buffers.
REVIEW is a plist with :git-dir, the admin directory of the review
worktree, and :worktree, as `reviewnator--current-review' or a review
candidate of `reviewnator-list-reviews' gives.  The worktree directory may
be gone.  Ask first.  When unsent notes remain, offer to submit them
first (which cancels the finish), copy them as Markdown and finish,
discard them and finish, or cancel.  Sent notes go without a question.
Then call `reviewnator-finish-functions' and kill the buffers.

In a peer review, the first offer is to post the notes, with the
choice of `reviewnator-post-batch', and then to go on with the finish.
For an open pull request, the verdict comes next, as
`reviewnator-verdict-flow'.  A failed post or verdict signals a
`user-error' and removes nothing, so the reviewer can retry.  The
finish never merges.  Return the removed worktree, or nil when the
finish did not happen."
  (let* ((git-dir (file-name-as-directory (plist-get review :git-dir)))
         (worktree (file-name-as-directory (plist-get review :worktree)))
         (state (reviewnator-git-read-state
                 (reviewnator-git-state-file-in git-dir)))
         (id (plist-get state :id))
         (peer (reviewnator-git-peer-review-p state))
         (missing (not (file-directory-p worktree)))
         (unsent (reviewnator-notes-unsent-count git-dir)))
    (when (yes-or-no-p (format "Finish review #%s and remove its worktree? " id))
      (pcase (if (zerop unsent)
                 "Discard and finish"
               (reviewnator--finish-unsent-choice id unsent missing peer))
        ("Submit first"
         (let ((default-directory worktree))
           (call-interactively #'reviewnator-submit))
         nil)
        ("Cancel"
         (message "#%s: the review is not finished" id)
         nil)
        (choice
         (pcase choice
           ("Post first"
            (reviewnator-post-batch (list :git-dir git-dir :worktree worktree)))
           ("Copy as Markdown, then finish"
            ;; The refs are shared, so the clone reads them when the
            ;; worktree is gone.
            (let ((review (list :git-dir git-dir
                                :worktree (if missing (plist-get state :clone) worktree))))
              (reviewnator--copy-batch review (reviewnator--unsent-batch review)))))
         (when (and peer
                    (not (memq (plist-get state :state) reviewnator-host-closed-states)))
           (reviewnator-verdict-flow (list :git-dir git-dir :worktree worktree)))
         (condition-case err
             (reviewnator-git-finish git-dir)
           (reviewnator-git-error
            (user-error "#%s: cannot finish the review: git %s: %s"
                        id (string-join (plist-get (cdr err) :args) " ")
                        (string-trim (plist-get (cdr err) :err)))))
         (run-hook-wrapped 'reviewnator-finish-functions
                           #'reviewnator--run-finish-function worktree)
         (reviewnator--kill-worktree-buffers worktree)
         (message "#%s: the review is finished and its worktree %s is removed"
                  id (directory-file-name worktree))
         worktree)))))

;;;###autoload
(defun reviewnator-finish ()
  "Finish the review of the current review worktree.
Remove the review worktree, its private refs and its buffers, so nothing
is left behind.  Unsent review notes are never lost by accident: submit
\(post, in a peer review), copy or discard them first.  A peer review
of an open pull request asks for the verdict before the worktree goes.
See `reviewnator-finish-review'."
  (interactive)
  (let ((review (reviewnator--current-review)))
    (reviewnator-check-interrupted (plist-get review :worktree))
    (reviewnator-finish-review review)))

(transient-append-suffix 'reviewnator-menu "o" '("f" "Finish the review" reviewnator-finish))

;;;; Worktree gone

;; A moved worktree never gets here: `reviewnator-git-reviews' repairs it
;; while it lists the reviews.

(defun reviewnator--open-missing (review)
  "Offer to restore the deleted worktree of REVIEW, or to finish REVIEW.
REVIEW is a review candidate of `reviewnator-list-reviews' whose worktree
directory is gone.  Restore brings the directory back with its reviewed
hunks and notes (`reviewnator-git-restore') and shows its status buffer.
Finish is `reviewnator-finish-review', with its offer for unsent notes.
When git lost the worktree's place, it is where the open step puts it,
as for the restore, so the finish functions get that directory."
  (let* ((id (plist-get review :id))
         (worktree (file-name-as-directory
                    (or (plist-get review :worktree)
                        (reviewnator-git-worktree-directory (plist-get review :clone) id))))
         (review (plist-put (copy-sequence review) :worktree worktree))
         (choice (completing-read
                  (format "#%s: the review worktree %s is missing. %s"
                          id (abbreviate-file-name worktree)
                          (format-prompt "Restore it or finish the review" "Restore"))
                  '("Restore" "Finish") nil t nil nil "Restore")))
    (if (equal choice "Finish")
        (reviewnator-finish-review review)
      (let ((restored (condition-case err
                          (reviewnator-git-restore (plist-get review :git-dir))
                        (reviewnator-git-error
                         (user-error "#%s: cannot restore the review worktree: git %s: %s"
                                     id (string-join (plist-get (cdr err) :args) " ")
                                     (string-trim (plist-get (cdr err) :err)))))))
        (reviewnator-magit-show restored)
        (message "#%s: the review worktree %s is restored, with its reviewed hunks and notes"
                 id (abbreviate-file-name (directory-file-name restored)))))))

;;;; Notes from source files and under the code

(defun reviewnator--source-note-source (worktree)
  "Return (ORIGIN . DATA) for a note on this source file of WORKTREE.
With an active region the origin is `source-region', else
`source-line'.  See those methods of `reviewnator-notes-location'."
  (unless (and buffer-file-name (file-in-directory-p buffer-file-name worktree))
    (user-error "Write a note from the review status buffer or a file of the review worktree"))
  (let* ((file (file-relative-name buffer-file-name worktree))
         (status (reviewnator-git-file-status worktree file))
         (region (use-region-p))
         (start (if region (region-beginning) (point)))
         (end (if region (region-end) (point))))
    (cons (if region 'source-region 'source-line)
          (list :file file
                :old-file (cdr status)
                :status (car status)
                :first-line (line-number-at-pos start t)
                :last-line (line-number-at-pos end t)
                :end-bol (and region (save-excursion (goto-char end) (bolp)))))))

(defun reviewnator--source-note-at-point (git-dir)
  "Return the id of the unsent note shown under the code at point, or nil.
GIT-DIR is the git directory of the review.  Notes show under the code
only when `reviewnator-show-notes-under-code' is non-nil.  When several
notes are shown on the line at point, ask which."
  (let ((ids (reviewnator-notes-ids-at-line)))
    (if (cdr ids)
        (let ((choices (mapcar (lambda (id)
                                 (let ((note (reviewnator-notes-get git-dir id)))
                                   (cons (reviewnator--note-label note) id)))
                               ids)))
          (cdr (assoc (completing-read "Note: " choices nil t) choices)))
      (car ids))))

(defvar-local reviewnator--source-git-dir nil
  "Git directory of the review worktree of this source buffer, once known.")

(defun reviewnator--source-buffer-git-dir ()
  "Return the git directory of the review worktree of this source buffer, or nil."
  (or reviewnator--source-git-dir
      (setq reviewnator--source-git-dir
            (plist-get (reviewnator-git-review-worktree) :git-dir))))

(defun reviewnator--draw-source-notes ()
  "Show the new-side notes of this source file under their lines.
They are the notes of `reviewnator-notes-under-code'.
Do it only when `reviewnator-show-notes-under-code' is non-nil; else
remove what was shown."
  (reviewnator-notes-clear-overlays)
  (when-let* ((_ reviewnator-show-notes-under-code)
              (_ reviewnator-source-mode)
              (_ buffer-file-name)
              (git-dir (reviewnator--source-buffer-git-dir))
              (root (reviewnator-git-review-worktree-root default-directory))
              (file (file-relative-name buffer-file-name root)))
    (save-excursion
      (save-restriction
        (widen)
        (let ((count (count-lines (point-min) (point-max))))
          (dolist (note (reviewnator-notes-under-code (reviewnator-notes-read git-dir)))
            (let ((lines (plist-get note :lines)))
              (when (and lines
                         (eq (plist-get note :side) 'new)
                         (equal (plist-get note :file) file)
                         (<= (car lines) (max count 1)))
                (goto-char (point-min))
                (forward-line (1- (car lines)))
                (let ((start (point)))
                  (forward-line (- (min (cdr lines) count) (car lines)))
                  (reviewnator-notes-add-overlays start (line-end-position) note))))))))))

(defun reviewnator--source-notes-setup ()
  "Show the notes under the code when `reviewnator-source-mode' turns on.
Remove them when it turns off.  On `reviewnator-source-mode-hook'."
  (if reviewnator-source-mode
      (progn
        ;; A revert replaces the text, so the notes are drawn again after it.
        (add-hook 'after-revert-hook #'reviewnator--draw-source-notes nil t)
        (reviewnator--draw-source-notes))
    (remove-hook 'after-revert-hook #'reviewnator--draw-source-notes t)
    (reviewnator-notes-clear-overlays)))

(add-hook 'reviewnator-source-mode-hook #'reviewnator--source-notes-setup)

(defun reviewnator-redraw-notes-under-code (&optional git-dir)
  "Redraw the notes under the code of the review GIT-DIR, or of every review.
It redraws the source buffers of the review worktree and its review
status buffer, with or without `reviewnator-show-notes-under-code'.  It is
on `reviewnator-notes-change-functions', so every change of a notes file
calls it: a new, edited, deleted, sent or reopened note."
  (dolist (buffer (buffer-list))
    (with-current-buffer buffer
      (cond
       ((bound-and-true-p reviewnator-source-mode)
        (when (or (not git-dir)
                  (when-let* ((own (reviewnator--source-buffer-git-dir)))
                    (file-equal-p own git-dir)))
          (reviewnator--draw-source-notes)))
       ((and (bound-and-true-p reviewnator-status-mode)
             (derived-mode-p 'magit-status-mode))
        (when (or (not git-dir)
                  (when-let* ((own (plist-get (reviewnator-git-review-worktree) :git-dir)))
                    (file-equal-p own git-dir)))
          (reviewnator-magit-draw-notes)))))))

(add-hook 'reviewnator-notes-change-functions #'reviewnator-redraw-notes-under-code)

(provide 'reviewnator)
;;; reviewnator.el ends here
