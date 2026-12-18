;;; reviewnator-bitbucket.el --- The Bitbucket adapter of reviewnator -*- lexical-binding: t; -*-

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

;; The Bitbucket adapter: the `(eql bitbucket)' methods of the code host
;; seam `reviewnator-host'.  Parsing a pull request link, choosing the clone,
;; every `bkt' call, the facts of a pull request, the fork and state checks,
;; and the sorting of `bkt' and fetch errors into kinds.  `bkt' runs only
;; through `reviewnator-bitbucket--api'.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'reviewnator-git)
(require 'reviewnator-host)

(cl-defmethod reviewnator-host-parse-link ((_host (eql bitbucket)) text)
  "Parse TEXT as the link of a Bitbucket pull request.
TEXT is `https://bitbucket.org/<ws>/<repo>/pull-requests/<id>', optionally
followed by a path, a query or a fragment.  Surrounding whitespace is
ignored.  Return the plist (:workspace WS :repo REPO :id ID), with ID a
number, or nil when TEXT is not such a link."
  (let ((text (string-trim text)))
    (when (string-match (rx bos "https://bitbucket.org/"
                            (group (+ (not (in "/?#" space)))) "/"
                            (group (+ (not (in "/?#" space))))
                            "/pull-requests/" (group (+ digit))
                            (or eos (and (in "/?#") (* nonl))))
                        text)
      (list :workspace (match-string 1 text)
            :repo (match-string 2 text)
            :id (string-to-number (match-string 3 text))))))

(cl-defmethod reviewnator-host-link ((_host (eql bitbucket)) workspace repo id)
  "Return the canonical link of pull request ID of WORKSPACE/REPO.
It is `https://bitbucket.org/<ws>/<repo>/pull-requests/<id>', with no
path, query or fragment after the id."
  (format "https://bitbucket.org/%s/%s/pull-requests/%s" workspace repo id))

(cl-defmethod reviewnator-host-remote-names-p ((_host (eql bitbucket)) url workspace repo)
  "Return non-nil when the remote URL names WORKSPACE/REPO.
URL may be in SSH form (`git@host:ws/repo.git', `ssh://git@host/ws/repo')
or in HTTPS form (`https://user@host/ws/repo.git').  The host is not
checked.  The comparison ignores case."
  (and (stringp url)
       (let ((case-fold-search t))
         (string-match-p (rx-to-string
                          `(seq (in ":/") ,workspace "/" ,repo
                                (? ".git") (? "/") eos))
                         (string-trim url)))))

;;;; Error kinds

;; The texts below are those of git and of the Bitbucket API as `bkt' prints
;; them.  Network is checked before timeout, because ssh says "Connection
;; timed out" when the network is down.
(defconst reviewnator-bitbucket--error-patterns
  `((source-branch-gone . ,(rx "couldn't find remote ref refs/heads/"))
    (network . ,(rx (or (seq bol "ssh:")
                        "Could not read from remote repository"
                        "Could not resolve host"
                        "no such host"
                        "dial tcp"
                        "Connection refused"
                        "Network is unreachable")))
    (timeout . ,(rx (or "timed out" "timeout" "deadline exceeded")))
    (no-access . ,(rx (or (seq "Repository " (+ (not space)) " not found")
                          (seq bow (or "401" "403") eow)
                          "Forbidden" "Unauthorized" "Access denied")))
    (not-found . ,(rx (or (seq bow "404" eow) "Not Found" "not found"))))
  "Alist from an error kind to a regexp of its stderr, in the order tried.")

(defun reviewnator-bitbucket-error-kind (stderr)
  "Sort STDERR of a `bkt' call or of a fetch into an error kind.
Return one of the symbols `not-found' (the pull request does not exist),
`no-access' (the repository is missing or not readable), `timeout',
`source-branch-gone', `network' and `other'."
  (let ((case-fold-search nil))
    (or (car (seq-find (lambda (entry) (string-match-p (cdr entry) stderr))
                       reviewnator-bitbucket--error-patterns))
        'other)))

(defun reviewnator-bitbucket--first-line (stderr)
  "Return the first non-blank line of STDERR, or nil."
  (seq-find (lambda (line) (not (string-blank-p line)))
            (split-string stderr "\n")))

(cl-defmethod reviewnator-host-error-message ((_host (eql bitbucket)) id what stderr)
  "Return the error text for pull request ID when WHAT failed with STDERR.
WHAT names the step, such as \"fetch\" or \"Bitbucket request\".  The text
depends on the kind of the error (see `reviewnator-bitbucket-error-kind')
and quotes the first line of STDERR."
  (let ((line (or (reviewnator-bitbucket--first-line stderr) "no error output")))
    (pcase (reviewnator-bitbucket-error-kind stderr)
      ('source-branch-gone
       (string-match "couldn't find remote ref refs/heads/\\([^ \n]+\\)" stderr)
       (format "#%s: source branch %s is gone from Bitbucket" id (match-string 1 stderr)))
      ('not-found (format "#%s: pull request not found on Bitbucket: %s" id line))
      ('no-access (format "#%s: no access to the repository on Bitbucket: %s" id line))
      ('timeout (format "#%s: %s timed out: %s" id what line))
      (_ (format "#%s: %s failed: %s" id what line)))))

;;;; Pull request facts

(defun reviewnator-bitbucket--get (json &rest keys)
  "Return the value at the path KEYS in JSON, an alist with symbol keys."
  (let ((value json))
    (dolist (key keys value)
      (setq value (alist-get key value)))))

(defun reviewnator-bitbucket-pull-request-facts (json)
  "Return the facts of a pull request from JSON, its API object.
JSON is the alist that `reviewnator-bitbucket--api' returns for
`/repositories/<ws>/<repo>/pullrequests/<id>'.  The result is a plist
with :title, :author, :author-id (the account uuid of the author),
:description, :state (see `reviewnator-bitbucket--state'), :source and
:destination (branch names), :source-hash, :destination-hash (short
hashes), :source-repository (the full name of the source repository),
:from-fork (non-nil when it is not the destination repository, the pull
request's) and :closed-by (the name of who merged or declined it)."
  (let* ((get (apply-partially #'reviewnator-bitbucket--get json))
         (source-repository (funcall get 'source 'repository 'full_name))
         (repository (funcall get 'destination 'repository 'full_name)))
    (list :title (funcall get 'title)
          :author (funcall get 'author 'display_name)
          :author-id (funcall get 'author 'uuid)
          :description (funcall get 'description)
          :state (reviewnator-bitbucket--state (funcall get 'state))
          :source (funcall get 'source 'branch 'name)
          :destination (funcall get 'destination 'branch 'name)
          :source-hash (funcall get 'source 'commit 'hash)
          :destination-hash (funcall get 'destination 'commit 'hash)
          :source-repository source-repository
          :from-fork (reviewnator-host-from-fork-p source-repository repository)
          :closed-by (funcall get 'closed_by 'display_name))))

(defun reviewnator-bitbucket--state (state)
  "Return the facts' :state for STATE, the `state' of the API.
`OPEN', `MERGED' and `DECLINED' are `open', `merged' and `closed'; see
`reviewnator-host-bitbucket-states'.  Another, such as `SUPERSEDED',
stays the string, which `reviewnator-host-check-state' refuses."
  (alist-get state reviewnator-host-bitbucket-states state nil #'equal))

;;;; bkt

(defcustom reviewnator-bitbucket-program "bkt"
  "The `bkt' program that reads the Bitbucket API."
  :type 'string
  :group 'reviewnator)

(defcustom reviewnator-bitbucket-timeout 15
  "Seconds after which a `bkt' call is stopped and counts as timed out."
  :type 'number
  :group 'reviewnator)

(define-error 'reviewnator-bitbucket-error "Bitbucket request failed" 'reviewnator-host-error)

(defun reviewnator-bitbucket--parse-json (text)
  "Parse TEXT as JSON into alists and lists, with null and false as nil."
  (if (string-blank-p text)
      nil
    (json-parse-string text :object-type 'alist :array-type 'list
                       :null-object nil :false-object nil)))

(defun reviewnator-bitbucket--arguments (path method body)
  "Return the arguments of `bkt' for `bkt api PATH'.
METHOD and BODY, when non-nil, add `-X METHOD --input BODY'."
  (append (list "api" path)
          (when method (list "-X" method))
          (when body (list "--input" body))))

(defun reviewnator-bitbucket--finish (arguments out err exit callback)
  "Log the `bkt' call with ARGUMENTS and pass its result to CALLBACK.
ARGUMENTS are those of `reviewnator-bitbucket--arguments'; the second is
the API path.  OUT and ERR are its output and error output, EXIT its
exit code or a string that says why it ended.  CALLBACK gets the parsed
JSON and nil, or nil and the error plist (:kind KIND :err ERR :path
PATH)."
  (reviewnator-git-log default-directory (cons reviewnator-bitbucket-program arguments) exit err)
  (let ((path (cadr arguments))
        result error)
    (if (eql exit 0)
        (condition-case parse-error
            (setq result (reviewnator-bitbucket--parse-json out))
          (error (setq error (list :kind 'other
                                   :err (format "bkt returned no JSON: %s"
                                                (error-message-string parse-error))
                                   :path path))))
      (setq error (list :kind (reviewnator-bitbucket-error-kind err) :err err :path path)))
    (funcall callback result error)))

(defun reviewnator-bitbucket--start (arguments callback)
  "Start `bkt' with ARGUMENTS and return (PROCESS . FINISH).
ARGUMENTS are those of `reviewnator-bitbucket--arguments'.  CALLBACK is
called as in `reviewnator-bitbucket--finish' when the process ends or
after `reviewnator-bitbucket-timeout' seconds.  FINISH, a function of
the process, ends the call once the process has ended; the sentinel
calls it, and `reviewnator-host-wait' when the sentinel is late."
  (let* ((default-directory (expand-file-name "~/"))
         (program (or (executable-find reviewnator-bitbucket-program)
                      (user-error "Cannot find `%s' on `exec-path'"
                                  reviewnator-bitbucket-program)))
         (err-file (make-temp-file "reviewnator-bkt-err-"))
         (out-buffer (generate-new-buffer " *reviewnator-bkt*" t))
         (timed-out nil)
         (timer nil)
         (finish
          (reviewnator-host-finish-once
           (lambda (process)
             (when timer (cancel-timer timer))
             (let ((out (with-current-buffer out-buffer (buffer-string)))
                   (err (with-temp-buffer
                          (insert-file-contents err-file)
                          (buffer-string))))
               (kill-buffer out-buffer)
               (delete-file err-file)
               (if timed-out
                   (reviewnator-bitbucket--finish
                    arguments "" (format "bkt timed out after %s s\n%s"
                                         reviewnator-bitbucket-timeout err)
                    "timeout" callback)
                 (reviewnator-bitbucket--finish
                  arguments out err (process-exit-status process) callback))))))
         (process
          (make-process
           :name "reviewnator-bkt"
           :buffer out-buffer
           :connection-type 'pipe
           :noquery t
           ;; The error output goes to a file, so that all of it is there
           ;; when the sentinel runs.
           :command (append (list "sh" "-c" "e=$1; shift; exec \"$@\" 2>\"$e\""
                                  "sh" err-file program)
                            arguments)
           :sentinel
           (lambda (process _event)
             (unless (process-live-p process)
               (funcall finish process))))))
    (setq timer (run-at-time reviewnator-bitbucket-timeout nil
                             (lambda ()
                               (when (process-live-p process)
                                 (setq timed-out t)
                                 (delete-process process)))))
    (cons process finish)))

(defun reviewnator-bitbucket--api (path &optional callback method body)
  "Run `bkt api PATH' and return its parsed JSON.
PATH is an API path such as `/repositories/<ws>/<repo>/pullrequests/<id>'.
METHOD, such as \"POST\", and BODY, a JSON string, are sent with
`-X METHOD --input BODY'; without them the call is a GET.
Objects become alists with symbol keys, arrays lists, null and false nil.
A call that fails or runs longer than `reviewnator-bitbucket-timeout'
seconds signals `reviewnator-bitbucket-error' with the data
\(:kind KIND :err STDERR :path PATH); KIND is as in
`reviewnator-bitbucket-error-kind'.

With CALLBACK, run asynchronously and return the process.  CALLBACK is
called with two arguments: the parsed JSON and nil, or nil and the error
plist.

This is the only function that runs `bkt'.  The command line and the
error output go to `*reviewnator-log*'."
  (if callback
      (car (reviewnator-bitbucket--start (reviewnator-bitbucket--arguments path method body)
                                       callback))
    (let* ((outcome nil)
           (started (reviewnator-bitbucket--start
                     (reviewnator-bitbucket--arguments path method body)
                     (lambda (result error) (setq outcome (list result error))))))
      (reviewnator-host-wait (car started) (cdr started) (lambda () outcome))
      (when (cadr outcome)
        (signal 'reviewnator-bitbucket-error (cadr outcome)))
      (car outcome))))

;;;; Pull request

;;;; Full SHA

(defun reviewnator-bitbucket-full-sha (workspace repo hash)
  "Return the full SHA of the commit HASH in WORKSPACE/REPO.
The API gives 12-character hashes, and git fetches a commit only by its
full SHA.  Ask `/repositories/<ws>/<repo>/commit/<hash>', whose `.hash'
is the full SHA.  A HASH of 40 hex digits is returned as it is, with no
request.  A failed request, or an answer with no full SHA, signals
`reviewnator-bitbucket-error'."
  (if (string-match-p "\\`[0-9a-f]\\{40\\}\\'" hash)
      hash
    (let* ((path (format "/repositories/%s/%s/commit/%s" workspace repo hash))
           (full (alist-get 'hash (reviewnator-bitbucket--api path))))
      (unless (and (stringp full) (string-match-p "\\`[0-9a-f]\\{40\\}\\'" full))
        (signal 'reviewnator-bitbucket-error
                (list :kind 'other :err (format "no full SHA for %s in the answer\n" hash)
                      :path path)))
      full)))

;;;; Checks

(defun reviewnator-bitbucket--check-not-fork (workspace repo id facts)
  "Signal a `user-error' when pull request ID of WORKSPACE/REPO is from a fork.
FACTS are its facts, see `reviewnator-bitbucket-pull-request-facts'."
  (let ((full-name (concat workspace "/" repo))
        (source-repository (plist-get facts :source-repository)))
    ;; These texts end with a period, so they go through "%s".
    (when (and source-repository (not (string= source-repository full-name)))
      (user-error "%s" (format "#%s comes from the fork %s. %s"
                               id source-repository
                               (format "reviewnator reviews only branches of %s." full-name))))))

;;;; Merged and declined pull requests

;; An open pull request is fetched by its branch names.  A merged or
;; declined one is fetched by the full SHAs of the two commits Bitbucket
;; kept: its source branch may be deleted (`close_source_branch') or may
;; have moved on, and Bitbucket serves any commit by its full SHA.
;;
;; Open check 4, `SUPERSEDED': the fourth state of the API, a pull request
;; closed because a newer one replaced it; kapital has none.  It is
;; closed like a declined one and its object has the same
;; `.source.commit.hash' and `.destination.commit.hash', and Bitbucket
;; serves any commit by full SHA (facts.md), so this SHA fetch would
;; serve it with no extra code.  Not tried on Bitbucket (no such pull
;; request to try); the spec refuses it anyway, in
;; the `reviewnator-host-check' of Bitbucket.

(cl-defmethod reviewnator-host-fetch-refspecs ((_host (eql bitbucket)) workspace repo id facts)
  "Return what to fetch for pull request ID of WORKSPACE/REPO, or nil.
For a merged or declined pull request, return (:fetch-source S
:fetch-destination D), the full SHAs of :source-hash and
:destination-hash of FACTS (see `reviewnator-bitbucket-full-sha').  For
another, return nil: its branches are fetched.  A failed expansion is a
`user-error' that names the hash."
  (when (memq (plist-get facts :state) reviewnator-host-closed-states)
    (let ((expand
           (lambda (hash)
             (condition-case err
                 (reviewnator-bitbucket-full-sha workspace repo hash)
               (reviewnator-bitbucket-error
                (user-error "#%s: cannot expand commit %s to a full SHA: %s"
                            id hash (or (car (split-string (or (plist-get (cdr err) :err) "")
                                                           "\n" t "[ \t]+"))
                                        "no error output")))))))
      (list :fetch-source (funcall expand (plist-get facts :source-hash))
            :fetch-destination (funcall expand (plist-get facts :destination-hash))))))

;;;; Comments

;; Not `bkt pr comment': on Cloud it has no range and no comment on a
;; whole file.

(defun reviewnator-bitbucket-comment-request (place body drafts)
  "Return the JSON object that posts a comment with BODY at PLACE.
PLACE is a neutral place of `reviewnator-host-post-comment'.  The object
is an alist for `json-serialize': `content.raw' is BODY; PLACE nil
gives no `inline', (:file F) `inline.path' alone, lines N to M on the
new side `inline.to' M (and `start_to' N when N < M), on the old side
`inline.from' M (and `start_from' N).  DRAFTS adds `\"pending\": true'.
This function is pure."
  (let* ((file (plist-get place :file))
         (first (plist-get place :first))
         (last (plist-get place :last))
         (old (eq (plist-get place :side) 'old))
         (inline (when file
                   (append (list (cons 'path file))
                           (when last
                             (list (cons (if old 'from 'to) last)))
                           (when (and first last (< first last))
                             (list (cons (if old 'start_from 'start_to) first)))))))
    (append (list (list 'content (cons 'raw body)))
            (when inline (list (cons 'inline inline)))
            (when drafts (list (cons 'pending t))))))

(cl-defmethod reviewnator-host-post-comment ((_host (eql bitbucket)) workspace repo id
                                           _commit place body drafts)
  "Post a comment with BODY at PLACE on pull request ID of WORKSPACE/REPO.
See `reviewnator-host-post-comment' for PLACE, DRAFTS and the value; the
reviewed commit is not needed.  The
call is `POST /repositories/<ws>/<repo>/pullrequests/<id>/comments',
synchronous.  A failure signals `reviewnator-bitbucket-error'."
  (let ((json (reviewnator-bitbucket--api
               (format "/repositories/%s/%s/pullrequests/%s/comments" workspace repo id)
               nil "POST"
               (json-serialize (reviewnator-bitbucket-comment-request place body drafts)))))
    (list :id (reviewnator-bitbucket--get json 'id)
          :link (reviewnator-bitbucket--get json 'links 'html 'href)
          :pending (and (reviewnator-bitbucket--get json 'pending) t))))

;;;; Verdict

;; Bitbucket Cloud has no way to reopen a declined pull request, so
;; Decline asks first.
(cl-defmethod reviewnator-host-verdicts ((_host (eql bitbucket)))
  "Return the verdicts of Bitbucket: Approve, Request changes, Decline."
  '((:verdict approve :label "Approve" :report "approved")
    (:verdict request-changes :label "Request changes" :report "changes requested")
    (:verdict close :label "Decline" :report "declined"
              :confirm "Decline #%s? Bitbucket cannot reopen a declined pull request. ")))

(defconst reviewnator-bitbucket--verdict-calls
  '((approve . "approve") (request-changes . "request-changes") (close . "decline"))
  "The last part of the API path of each verdict Bitbucket has.")

(cl-defmethod reviewnator-host-verdict ((_host (eql bitbucket)) workspace repo id _commit
                                      verdict)
  "Give VERDICT on pull request ID of WORKSPACE/REPO.
VERDICT is `approve', `request-changes' or `close'; the reviewed commit
is not used.  The call is
`POST /repositories/<ws>/<repo>/pullrequests/<id>/<call>', with CALL
`approve', `request-changes' or `decline', synchronous, with no body.
Bitbucket has no verdict `comment'.  A failure signals
`reviewnator-bitbucket-error'."
  (let ((call (alist-get verdict reviewnator-bitbucket--verdict-calls)))
    (unless call
      (error "Bitbucket has no verdict %S" verdict))
    (reviewnator-bitbucket--api
     (format "/repositories/%s/%s/pullrequests/%s/%s" workspace repo id call)
     nil "POST")))

;;;; The adapter

(cl-defmethod reviewnator-host-name ((_host (eql bitbucket)))
  "Return the name of Bitbucket."
  "Bitbucket")

(cl-defmethod reviewnator-host-state-name ((_host (eql bitbucket)) state)
  "Return Bitbucket's word for STATE: \"open\", \"merged\" or \"declined\".
Another STATE, a string of the API, is returned in lower case."
  (pcase state
    ('open "open")
    ('merged "merged")
    ('closed "declined")
    (_ (downcase (format "%s" state)))))

(cl-defmethod reviewnator-host-pull-request ((_host (eql bitbucket)) workspace repo id
                                           &optional callback)
  "Return the facts of pull request ID of WORKSPACE/REPO, read with `bkt'.
The API object is the JSON of `/repositories/<ws>/<repo>/pullrequests/<id>';
see `reviewnator-bitbucket-pull-request-facts' for its facts.  With
CALLBACK, read asynchronously; see `reviewnator-host-pull-request'."
  (let ((path (format "/repositories/%s/%s/pullrequests/%s" workspace repo id)))
    (if callback
        (reviewnator-bitbucket--api
         path
         (lambda (json error)
           (funcall callback (and (not error) (reviewnator-bitbucket-pull-request-facts json))
                    error)))
      (reviewnator-bitbucket-pull-request-facts (reviewnator-bitbucket--api path)))))

(cl-defmethod reviewnator-host-current-user ((_host (eql bitbucket)))
  "Return the account uuid of the Bitbucket user, `.uuid' of `/user'."
  (alist-get 'uuid (reviewnator-bitbucket--api "/user")))

(cl-defmethod reviewnator-host-check ((_host (eql bitbucket)) workspace repo id facts)
  "Refuse pull request ID of WORKSPACE/REPO from a fork or in an unknown state.
FACTS are its facts."
  (reviewnator-bitbucket--check-not-fork workspace repo id facts)
  (reviewnator-host-check-state 'bitbucket id facts))

;; Open check 2 of the peer review spec: the public API has no call that
;; publishes draft comments; "Finish review" in the browser does.
(cl-defmethod reviewnator-host-capabilities ((_host (eql bitbucket)))
  "Return the capabilities of Bitbucket.
A verdict does not publish drafts, and waiting drafts do not block a
published comment."
  (list :publish-drafts nil :drafts-block-publishing nil))

;; A draft comment is visible only to its author, and the API has no
;; list of them.
(cl-defmethod reviewnator-host-waiting-drafts ((_host (eql bitbucket)) _workspace _repo _id)
  "Return nil: Bitbucket cannot tell how many draft comments wait."
  nil)

(provide 'reviewnator-bitbucket)
;;; reviewnator-bitbucket.el ends here
