;;; reviewnator-github.el --- The GitHub adapter of reviewnator -*- lexical-binding: t; -*-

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

;; The GitHub adapter: the `(eql github)' methods of the code host seam
;; `reviewnator-host', for github.com.  Parsing a pull request link,
;; choosing the clone, every `gh' call, the facts of a pull request, the
;; fork and state checks, what to fetch, posting comments (drafts go into
;; the reviewer's pending review), the verdict (which submits the pending
;; review), and the sorting of `gh' and fetch errors into kinds.  `gh' runs only through
;; `reviewnator-github--api'.

;;; Code:

(require 'seq)
(require 'subr-x)
(require 'reviewnator-git)
(require 'reviewnator-host)

;;;; Links

(cl-defmethod reviewnator-host-parse-link ((_host (eql github)) text)
  "Parse TEXT as the link of a GitHub pull request.
TEXT is `https://github.com/<owner>/<repo>/pull/<n>', optionally
followed by a path such as `/files', a query or a fragment.
Surrounding whitespace is ignored.  Return the plist (:workspace OWNER
:repo REPO :id N), with N a number, or nil when TEXT is not such a
link."
  (let ((text (string-trim text)))
    (when (string-match (rx bos "https://github.com/"
                            (group (+ (not (in "/?#" space)))) "/"
                            (group (+ (not (in "/?#" space))))
                            "/pull/" (group (+ digit))
                            (or eos (and (in "/?#") (* nonl))))
                        text)
      (list :workspace (match-string 1 text)
            :repo (match-string 2 text)
            :id (string-to-number (match-string 3 text))))))

(cl-defmethod reviewnator-host-link ((_host (eql github)) workspace repo id)
  "Return the canonical link of pull request ID of WORKSPACE/REPO.
It is `https://github.com/<owner>/<repo>/pull/<n>', with no path, query
or fragment after the number."
  (format "https://github.com/%s/%s/pull/%s" workspace repo id))

(cl-defmethod reviewnator-host-remote-names-p ((_host (eql github)) url workspace repo)
  "Return non-nil when the remote URL names WORKSPACE/REPO.
URL may be in SSH form (`git@github.com:owner/repo.git',
`ssh://git@github.com/owner/repo') or in HTTPS form
\(`https://github.com/owner/repo.git').  The host is not checked.  The
comparison ignores case."
  (and (stringp url)
       (let ((case-fold-search t))
         (string-match-p (rx-to-string
                          `(seq (in ":/") ,workspace "/" ,repo
                                (? ".git") (? "/") eos))
                         (string-trim url)))))

;;;; Error kinds

;; `gh api' prints `gh: <message> (HTTP <code>)' on standard error and the
;; JSON error body on standard output; a GraphQL error comes as
;; {"errors": [...]} on standard output, with its message on standard
;; error too.  An entry of `errors' is an object or a plain string
;; (facts.md, live checks 4, 5 and 8).

(defun reviewnator-github--parse-json (text)
  "Parse TEXT as JSON into alists and lists, with null and false as nil."
  (if (string-blank-p text)
      nil
    (json-parse-string text :object-type 'alist :array-type 'list
                       :null-object nil :false-object nil)))

(defun reviewnator-github--first-line (text)
  "Return the first non-blank line of TEXT, trimmed, or nil."
  (when-let* ((line (seq-find (lambda (line) (not (string-blank-p line)))
                              (split-string text "\n"))))
    (string-trim line)))

(defun reviewnator-github--error-entry (entry)
  "Return the text of ENTRY of the `errors' of a GitHub error body, or nil.
An object gives its `message', after its `field' and a colon when it has
one; a string is used as it is.  An empty text is nil."
  (let ((text (if (stringp entry)
                  entry
                (let ((message (alist-get 'message entry))
                      (field (alist-get 'field entry)))
                  (if (and field message) (format "%s: %s" field message) message)))))
    (and (stringp text) (not (string-blank-p text)) (string-trim text))))

(defun reviewnator-github-error-text (stderr out)
  "Return the error text of a failed `gh api' call, one line.
STDERR is its standard error, OUT its standard output, the JSON error
body when there is one.  The text is the first line of STDERR, then
the body's `message' unless STDERR says it already, then the entries of
the body's `errors' (see `reviewnator-github--error-entry'), joined with
\"; \".  This function is pure."
  (let* ((body (ignore-errors (reviewnator-github--parse-json out)))
         (body (and (consp body) (consp (car body)) body))
         (message (alist-get 'message body))
         (text (or (reviewnator-github--first-line stderr) ""))
         (separator ": "))
    (when (stringp message)
      (setq text (reviewnator-github--join text message separator)))
    (dolist (entry (alist-get 'errors body) text)
      (when-let* ((piece (reviewnator-github--error-entry entry))
                  ((not (string-search piece text))))
        (setq text (reviewnator-github--join text piece separator)
              separator "; ")))))

(defun reviewnator-github--join (text piece separator)
  "Return TEXT with PIECE after SEPARATOR, or TEXT when it has PIECE already."
  (cond ((string-search piece text) text)
        ((string-empty-p text) piece)
        (t (concat text separator piece))))

;; Network is checked before timeout, because ssh says "Connection timed
;; out" when the network is down.
(defconst reviewnator-github--error-patterns
  `((source-branch-gone . ,(rx "couldn't find remote ref refs/pull/"))
    (network . ,(rx (or "error connecting to"
                        (seq bol "ssh:")
                        "Could not read from remote repository"
                        "Could not resolve host"
                        "Connection refused"
                        "Network is unreachable")))
    (timeout . ,(rx (or "timed out" "timeout")))
    (no-access . ,(rx "(HTTP " (or "401" "403") ")"))
    (not-found . ,(rx (or "(HTTP 404)" "Could not resolve to a"))))
  "Alist from an error kind to a regexp of its error text, in the order tried.")

(defun reviewnator-github-error-kind (text)
  "Sort TEXT, the error text of a `gh' call or of a fetch, into a kind.
TEXT is as `reviewnator-github-error-text' gives it, or the error output
of git.  Return one of the symbols `not-found', `no-access', `timeout',
`network', `source-branch-gone' and `other'."
  (let ((case-fold-search nil))
    (or (car (seq-find (lambda (entry) (string-match-p (cdr entry) text))
                       reviewnator-github--error-patterns))
        'other)))

(cl-defmethod reviewnator-host-error-message ((_host (eql github)) id what text)
  "Return the error text for pull request ID when WHAT failed with TEXT.
WHAT names the step, such as \"fetch\" or \"GitHub request\".  The text
depends on the kind of the error (see `reviewnator-github-error-kind')
and quotes the first line of TEXT."
  (let ((line (or (reviewnator-github--first-line text) "no error output")))
    (pcase (reviewnator-github-error-kind text)
      ('source-branch-gone
       (string-match "couldn't find remote ref \\(refs/pull/[^ \n]+\\)" text)
       (format "#%s: %s is gone from GitHub" id (match-string 1 text)))
      ('not-found (format "#%s: pull request not found on GitHub: %s" id line))
      ('no-access (format "#%s: no access to the repository on GitHub: %s" id line))
      ('timeout (format "#%s: %s timed out: %s" id what line))
      (_ (format "#%s: %s failed: %s" id what line)))))

;;;; gh

(defcustom reviewnator-github-program "gh"
  "The `gh' program that calls the GitHub API."
  :type 'string
  :group 'reviewnator)

(defcustom reviewnator-github-timeout 15
  "Seconds after which a `gh' call is stopped and counts as timed out."
  :type 'number
  :group 'reviewnator)

(define-error 'reviewnator-github-error "GitHub request failed" 'reviewnator-host-error)

(defun reviewnator-github--arguments (path method body)
  "Return the arguments of `gh' for `gh api PATH'.
METHOD adds `--method METHOD'; BODY non-nil adds `--input -', which
reads the body on standard input."
  (append (list "api" path)
          (when method (list "--method" method))
          (when body (list "--input" "-"))))

(defun reviewnator-github--finish (arguments out err exit callback)
  "Log the `gh' call with ARGUMENTS and pass its result to CALLBACK.
ARGUMENTS are those of `reviewnator-github--arguments'; the second is the
API path.  OUT and ERR are its output and error output, EXIT its exit
code, or `timeout' when it was stopped.  CALLBACK gets the parsed JSON
and nil, or nil and the error plist (:kind KIND :err TEXT :path PATH),
TEXT as `reviewnator-github-error-text' gives it."
  (reviewnator-git-log default-directory (cons reviewnator-github-program arguments) exit err)
  (let ((path (cadr arguments))
        result error)
    (cond ((eq exit 'timeout)
           (setq error (list :kind 'timeout
                             :err (format "gh timed out after %s s" reviewnator-github-timeout)
                             :path path)))
          ((eql exit 0)
           (condition-case parse-error
               (setq result (reviewnator-github--parse-json out))
             (error (setq error (list :kind 'other
                                      :err (format "gh returned no JSON: %s"
                                                   (error-message-string parse-error))
                                      :path path)))))
          (t
           (let ((text (reviewnator-github-error-text err out)))
             (setq error (list :kind (reviewnator-github-error-kind text) :err text
                               :path path)))))
    (funcall callback result error)))

(defun reviewnator-github--start (arguments body callback)
  "Start `gh' with ARGUMENTS, send it BODY, and return (PROCESS . FINISH).
ARGUMENTS are those of `reviewnator-github--arguments'; BODY, a string or
nil, goes to its standard input.  CALLBACK is called as in
`reviewnator-github--finish' when the process ends or after
`reviewnator-github-timeout' seconds.  FINISH, a function of the
process, ends the call once the process has ended; the sentinel calls
it, and `reviewnator-host-wait' when the sentinel is late."
  (let* ((default-directory (expand-file-name "~/"))
         (program (or (executable-find reviewnator-github-program)
                      (user-error "Cannot find `%s' on `exec-path'"
                                  reviewnator-github-program)))
         (err-file (make-temp-file "reviewnator-gh-err-"))
         (out-buffer (generate-new-buffer " *reviewnator-gh*" t))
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
               (reviewnator-github--finish
                arguments out err (if timed-out 'timeout (process-exit-status process))
                callback)))))
         (process
          (make-process
           :name "reviewnator-gh"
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
    (setq timer (run-at-time reviewnator-github-timeout nil
                             (lambda ()
                               (when (process-live-p process)
                                 (setq timed-out t)
                                 (delete-process process)))))
    (when body
      (process-send-string process body))
    (process-send-eof process)
    (cons process finish)))

(defun reviewnator-github--api (path &optional callback method body)
  "Run `gh api PATH' and return its parsed JSON.
PATH is a REST path such as `/repos/<owner>/<repo>/pulls/<n>', or
`graphql' (see `reviewnator-github--graphql').  METHOD, such as \"POST\",
is sent with `--method'; BODY, a JSON string, on standard input with
`--input -'.  Without them the call is a GET.  Objects become alists
with symbol keys, arrays lists, null and false nil.  A call that fails
or runs longer than `reviewnator-github-timeout' seconds signals
`reviewnator-github-error' with the data (:kind KIND :err TEXT :path
PATH); TEXT is as `reviewnator-github-error-text' gives it, KIND as
`reviewnator-github-error-kind'.

With CALLBACK, run asynchronously and return the process.  CALLBACK is
called with two arguments: the parsed JSON and nil, or nil and the error
plist.

This is the only function that runs `gh'.  The command line and the
error output go to `*reviewnator-log*'."
  (let ((arguments (reviewnator-github--arguments path method body)))
    (if callback
        (car (reviewnator-github--start arguments body callback))
      (let* ((outcome nil)
             (started (reviewnator-github--start
                       arguments body
                       (lambda (result error) (setq outcome (list result error))))))
        (reviewnator-host-wait (car started) (cdr started) (lambda () outcome))
        (when (cadr outcome)
          (signal 'reviewnator-github-error (cadr outcome)))
        (car outcome)))))

(defun reviewnator-github--graphql (query variables &optional callback)
  "Run the GraphQL QUERY with VARIABLES through `reviewnator-github--api'.
VARIABLES is an alist for `json-serialize', or nil.  The query and its
variables go in the JSON body of `gh api graphql'.  CALLBACK is as in
`reviewnator-github--api'."
  (reviewnator-github--api "graphql" callback "POST"
                         (json-serialize
                          (list (cons 'query query)
                                (cons 'variables (or variables :null))))))

;;;; Pull request facts

(defun reviewnator-github--get (json &rest keys)
  "Return the value at the path KEYS in JSON, an alist with symbol keys."
  (let ((value json))
    (dolist (key keys value)
      (setq value (alist-get key value)))))

(defun reviewnator-github--state (json)
  "Return the facts' :state of the pull request JSON.
It is `merged' when `.merged' is true, else `open' or `closed' from
`.state'; a draft pull request is `open'.  Another `.state' stays the
string, which `reviewnator-host-check' refuses."
  (if (reviewnator-github--get json 'merged)
      'merged
    (pcase (reviewnator-github--get json 'state)
      ("open" 'open)
      ("closed" 'closed)
      (state state))))

(defun reviewnator-github-pull-request-facts (workspace repo json &optional issue)
  "Return the facts of pull request JSON of WORKSPACE/REPO.
JSON is the alist that `reviewnator-github--api' returns for
`/repos/<owner>/<repo>/pulls/<n>', ISSUE the one of
`/repos/<owner>/<repo>/issues/<n>', read only for a closed pull
request.  The result is a plist with :title, :author (the login),
:author-id (the user's id, a number), :description, :state (see
`reviewnator-github--state'), :source and :destination (branch names),
:source-hash and :destination-hash (full SHAs), :source-repository
\(the full name of the head repository, nil when the fork was deleted),
:from-fork (non-nil when it is not WORKSPACE/REPO) and :closed-by (the
login of who merged it, or of who closed it, from ISSUE)."
  (let* ((get (apply-partially #'reviewnator-github--get json))
         (state (reviewnator-github--state json))
         (source-repository (funcall get 'head 'repo 'full_name)))
    (list :title (funcall get 'title)
          :author (funcall get 'user 'login)
          :author-id (funcall get 'user 'id)
          :description (funcall get 'body)
          :state state
          :source (funcall get 'head 'ref)
          :destination (funcall get 'base 'ref)
          :source-hash (funcall get 'head 'sha)
          :destination-hash (funcall get 'base 'sha)
          :source-repository source-repository
          :from-fork (reviewnator-host-from-fork-p source-repository
                                                 (concat workspace "/" repo))
          :closed-by (pcase state
                       ('merged (funcall get 'merged_by 'login))
                       ('closed (reviewnator-github--get issue 'closed_by 'login))))))

;;;; Fetch

;; GitHub keeps `refs/pull/<n>/head' in the base repository for open,
;; closed and merged pull requests, and for forks, deleted ones
;; included; the source branch may be gone.  A merged or closed pull
;; request's destination is fetched by `.base.sha', which GitHub serves
;; by full SHA (facts.md, live check 6).
(cl-defmethod reviewnator-host-fetch-refspecs ((_host (eql github)) _workspace _repo id facts)
  "Return what to fetch for pull request ID, with FACTS its facts.
The value is (:fetch-source S :fetch-destination D).  S is always
`refs/pull/<id>/head'.  D is nil (the :destination branch of FACTS) for
an open pull request, its :destination-hash for a merged or closed
one."
  (list :fetch-source (format "refs/pull/%s/head" id)
        :fetch-destination (when (memq (plist-get facts :state) reviewnator-host-closed-states)
                             (plist-get facts :destination-hash))))

;;;; The pending review

;; A reviewer has at most one pending review per pull request, and
;; GitHub lists only the viewer's own (facts.md, live check 2).  Draft
;; comments are its threads; General and Description notes go into its
;; body, so they go out with the verdict.

(defconst reviewnator-github--pending-review-query
  "query($owner: String!, $repo: String!, $number: Int!) {
  repository(owner: $owner, name: $repo) {
    pullRequest(number: $number) {
      id
      reviews(states: PENDING, first: 1) {
        nodes { id fullDatabaseId body comments { totalCount } }
      }
    }
  }
}"
  "The GraphQL query of a pull request's node id and the viewer's pending review.")

(defconst reviewnator-github--add-review-mutation
  "mutation($pullRequestId: ID!, $commitOID: GitObjectID) {
  addPullRequestReview(input: {pullRequestId: $pullRequestId, commitOID: $commitOID}) {
    pullRequestReview { id fullDatabaseId body comments { totalCount } }
  }
}"
  "The GraphQL mutation that starts a pending review, with no event.")

(defconst reviewnator-github--add-thread-mutation
  "mutation($input: AddPullRequestReviewThreadInput!) {
  addPullRequestReviewThread(input: $input) {
    thread { comments(first: 1) { nodes { fullDatabaseId url } } }
  }
}"
  "The GraphQL mutation that adds a draft thread to a pending review.")

(defconst reviewnator-github--update-review-mutation
  "mutation($id: ID!, $body: String!) {
  updatePullRequestReview(input: {pullRequestReviewId: $id, body: $body}) {
    pullRequestReview { id }
  }
}"
  "The GraphQL mutation that changes the body of a pending review.")

(defun reviewnator-github--pull-request-node (workspace repo id)
  "Return the pull request ID of WORKSPACE/REPO with its pending review.
The value is the `pullRequest' object of
`reviewnator-github--pending-review-query': `id' (the node id, the
`.node_id' of REST) and `reviews.nodes', a list of the viewer's pending
review or empty."
  (reviewnator-github--get
   (reviewnator-github--graphql reviewnator-github--pending-review-query
                              (list (cons 'owner workspace) (cons 'repo repo)
                                    (cons 'number id)))
   'data 'repository 'pullRequest))

(defun reviewnator-github-pending-review (workspace repo id)
  "Return the reviewer's pending review of pull request ID of WORKSPACE/REPO.
The value is an alist with `id' (the node id), `fullDatabaseId' (a
string), `body' and `comments.totalCount', or nil when there is none."
  (car (reviewnator-github--get (reviewnator-github--pull-request-node workspace repo id)
                              'reviews 'nodes)))

(defun reviewnator-github--ensure-pending-review (workspace repo id commit)
  "Return the reviewer's pending review of pull request ID of WORKSPACE/REPO.
Start one at COMMIT, the reviewed commit, when there is none.  The
value is as `reviewnator-github-pending-review' gives it."
  (let ((node (reviewnator-github--pull-request-node workspace repo id)))
    (or (car (reviewnator-github--get node 'reviews 'nodes))
        (reviewnator-github--get
         (reviewnator-github--graphql
          reviewnator-github--add-review-mutation
          (append (list (cons 'pullRequestId (reviewnator-github--get node 'id)))
                  (when commit (list (cons 'commitOID commit)))))
         'data 'addPullRequestReview 'pullRequestReview))))

(defun reviewnator-github-review-body (old body)
  "Return the body of a pending review whose body was OLD, with BODY added.
It is OLD, a blank line, a line `---', a blank line and BODY; only BODY
when OLD is nil or blank.  This function is pure."
  (if (or (null old) (string-blank-p old))
      body
    (concat old "\n\n---\n\n" body)))

(cl-defmethod reviewnator-host-waiting-drafts ((_host (eql github)) workspace repo id)
  "Return how many draft comments of the reviewer wait on pull request ID.
ID is of WORKSPACE/REPO.  The count is the comments of the pending
review, plus one when its body is not blank; 0 when there is none."
  (if-let* ((review (reviewnator-github-pending-review workspace repo id)))
      (+ (or (reviewnator-github--get review 'comments 'totalCount) 0)
         (if (string-blank-p (or (reviewnator-github--get review 'body) "")) 0 1))
    0))

;;;; Comments

(defun reviewnator-github--place-fields (place names)
  "Return the fields that put a comment at PLACE, an alist.
PLACE is a neutral place on a file of `reviewnator-host-post-comment'.
NAMES is a plist of the field names of the request: :line, :side,
:start-line and :start-side name the fields of a comment on lines,
and :whole-file is the field of a comment on the whole file, a cons
\(NAME . VALUE).  Lines N to M give the line M on the side `RIGHT'
\(new) or `LEFT' (old), plus the first line N on the same side when N <
M; a whole file gives its field alone."
  (let ((first (plist-get place :first))
        (last (plist-get place :last))
        (side-value (if (eq (plist-get place :side) 'old) "LEFT" "RIGHT")))
    (if last
        (append (list (cons (plist-get names :line) last)
                      (cons (plist-get names :side) side-value))
                (when (and first (< first last))
                  (list (cons (plist-get names :start-line) first)
                        (cons (plist-get names :start-side) side-value))))
      (list (plist-get names :whole-file)))))

(defun reviewnator-github-comment-request (commit place body)
  "Return the JSON object that publishes a comment with BODY at PLACE.
PLACE is a neutral place on a file of `reviewnator-host-post-comment';
COMMIT the reviewed commit.  The object, an alist for `json-serialize',
is the body of `POST /repos/<owner>/<repo>/pulls/<n>/comments':
`body', `commit_id', `path', and `line', `side', `start_line',
`start_side', or `subject_type' \"file\".  This function is pure."
  (append (list (cons 'body body))
          (when commit (list (cons 'commit_id commit)))
          (list (cons 'path (plist-get place :file)))
          (reviewnator-github--place-fields
           place '( :line line :side side :start-line start_line :start-side start_side
                    :whole-file (subject_type . "file")))))

(defun reviewnator-github-thread-input (review place body)
  "Return the input of `addPullRequestReviewThread' for BODY at PLACE.
REVIEW is the node id of the pending review; PLACE a neutral place on a
file of `reviewnator-host-post-comment'.  The input, an alist for
`json-serialize', has `pullRequestReviewId', `body', `path', and
`line', `side', `startLine', `startSide', or `subjectType' \"FILE\".
This function is pure."
  (append (list (cons 'pullRequestReviewId review) (cons 'body body)
                (cons 'path (plist-get place :file)))
          (reviewnator-github--place-fields
           place '( :line line :side side :start-line startLine :start-side startSide
                    :whole-file (subjectType . "FILE")))))

(defun reviewnator-github--post-draft (workspace repo id commit place body)
  "Add a draft with BODY at PLACE to the pending review of pull request ID.
ID is of WORKSPACE/REPO; COMMIT is the reviewed commit, where a new
pending review starts.  A note on a file is a thread; a note with
PLACE nil goes into the review's body.  Return the value of
`reviewnator-host-post-comment'."
  (let ((review (reviewnator-github--ensure-pending-review workspace repo id commit)))
    (if (null place)
        (progn
          (reviewnator-github--graphql
           reviewnator-github--update-review-mutation
           (list (cons 'id (reviewnator-github--get review 'id))
                 (cons 'body (reviewnator-github-review-body
                              (reviewnator-github--get review 'body) body))))
          (list :id (reviewnator-github--get review 'fullDatabaseId)
                :link (reviewnator-host-link 'github workspace repo id)
                :pending t))
      (let* ((answer (reviewnator-github--graphql
                      reviewnator-github--add-thread-mutation
                      (list (cons 'input (reviewnator-github-thread-input
                                          (reviewnator-github--get review 'id) place body)))))
             (thread (reviewnator-github--get answer 'data 'addPullRequestReviewThread 'thread))
             (comment (car (reviewnator-github--get thread 'comments 'nodes))))
        ;; GitHub answers a null thread, with no error, for lines outside
        ;; the diff (facts.md, live check 2).
        (unless comment
          (signal 'reviewnator-github-error
                  (list :kind 'other
                        :err (format (concat "GitHub did not add the comment on %s:"
                                             " the lines are not part of the diff")
                                     (plist-get place :file))
                        :path "graphql")))
        (list :id (reviewnator-github--get comment 'fullDatabaseId)
              :link (reviewnator-github--get comment 'url)
              :pending t)))))

(defun reviewnator-github--post-published (workspace repo id commit place body)
  "Publish a comment with BODY at PLACE on pull request ID of WORKSPACE/REPO.
COMMIT is the reviewed commit.  A note on a file is a pull request
comment; a note with PLACE nil a comment on the conversation.  Return
the value of `reviewnator-host-post-comment'."
  (let ((json (if place
                  (reviewnator-github--api
                   (format "/repos/%s/%s/pulls/%s/comments" workspace repo id) nil "POST"
                   (json-serialize (reviewnator-github-comment-request commit place body)))
                (reviewnator-github--api
                 (format "/repos/%s/%s/issues/%s/comments" workspace repo id) nil "POST"
                 (json-serialize (list (cons 'body body)))))))
    (list :id (reviewnator-github--get json 'id)
          :link (reviewnator-github--get json 'html_url)
          :pending nil)))

(cl-defmethod reviewnator-host-post-comment ((_host (eql github)) workspace repo id
                                           commit place body drafts)
  "Post a comment with BODY at PLACE on pull request ID of WORKSPACE/REPO.
See `reviewnator-host-post-comment' for COMMIT, PLACE, DRAFTS and the
value.  A draft joins the reviewer's pending review, which starts at
COMMIT when there is none: a thread for a note on a file, the review's
body for a note with PLACE nil.  A published comment is a pull request
comment at COMMIT, or a comment on the conversation for PLACE nil.
The calls are synchronous.  A failure, and a thread GitHub did not
add, signal `reviewnator-github-error'."
  (if drafts
      (reviewnator-github--post-draft workspace repo id commit place body)
    (reviewnator-github--post-published workspace repo id commit place body)))

;;;; Verdict

;; A verdict submits the reviewer's pending review, which publishes its
;; drafts.  No body is sent: the pending review keeps the body its
;; General notes gave it, and GitHub accepts `COMMENT' with comments and
;; an empty body (facts.md, live check 4).

(defconst reviewnator-github--verdict-events
  '((approve . "APPROVE") (request-changes . "REQUEST_CHANGES") (comment . "COMMENT"))
  "The review event of each verdict that submits a review.")

(defun reviewnator-github-verdict-request (workspace repo id commit verdict review)
  "Return the call that gives VERDICT on pull request ID of WORKSPACE/REPO.
VERDICT is `approve', `request-changes', `comment' or `close'.  REVIEW
is the `fullDatabaseId' of the reviewer's pending review, or nil when
there is none; COMMIT is the reviewed commit, or nil.  The value is the
plist (:method METHOD :path PATH :body BODY), BODY an alist for
`json-serialize'.  With REVIEW, the pending review is submitted with
the verdict's event; without, a review is made at COMMIT with it.
`close' sets the pull request's state to closed.  This function is
pure."
  (let ((pull (format "/repos/%s/%s/pulls/%s" workspace repo id)))
    (if (eq verdict 'close)
        (list :method "PATCH" :path pull :body '((state . "closed")))
      (let ((event (or (alist-get verdict reviewnator-github--verdict-events)
                       (error "GitHub has no verdict %S" verdict))))
        (if review
            (list :method "POST" :path (format "%s/reviews/%s/events" pull review)
                  :body (list (cons 'event event)))
          (list :method "POST" :path (concat pull "/reviews")
                :body (append (when commit (list (cons 'commit_id commit)))
                              (list (cons 'event event)))))))))

(cl-defmethod reviewnator-host-verdict ((_host (eql github)) workspace repo id commit verdict)
  "Give VERDICT on pull request ID of WORKSPACE/REPO.
VERDICT is `approve', `request-changes', `comment' or `close'; COMMIT
the reviewed commit.  A verdict other than `close' submits the
reviewer's pending review, which publishes its drafts, or makes a
review at COMMIT when none is pending.  `close' closes the pull
request and leaves the drafts pending.  See
`reviewnator-github-verdict-request'.  The calls are synchronous.  A
failure, such as GitHub's refusal of Approve on one's own pull
request, signals `reviewnator-github-error' with GitHub's text."
  (let* ((review (unless (eq verdict 'close)
                   (reviewnator-github--get (reviewnator-github-pending-review workspace repo id)
                                          'fullDatabaseId)))
         (request (reviewnator-github-verdict-request workspace repo id commit verdict review)))
    (reviewnator-github--api (plist-get request :path) nil (plist-get request :method)
                           (json-serialize (plist-get request :body)))))

;;;; The adapter

(cl-defmethod reviewnator-host-name ((_host (eql github)))
  "Return the name of GitHub."
  "GitHub")

(cl-defmethod reviewnator-host-state-name ((_host (eql github)) state)
  "Return GitHub's word for STATE: \"open\", \"merged\" or \"closed\".
Another STATE, a string of the API, is returned in lower case."
  (downcase (format "%s" state)))

(cl-defmethod reviewnator-host-pull-request ((_host (eql github)) workspace repo id
                                           &optional callback)
  "Return the facts of pull request ID of WORKSPACE/REPO, read with `gh'.
They come from `GET /repos/<owner>/<repo>/pulls/<n>', and for a closed
pull request, which no one merged, from `GET .../issues/<n>' too (see
`reviewnator-github-pull-request-facts').  With CALLBACK, read
asynchronously; see `reviewnator-host-pull-request'."
  (let ((path (format "/repos/%s/%s/pulls/%s" workspace repo id))
        (issue-path (format "/repos/%s/%s/issues/%s" workspace repo id))
        (closed-p (lambda (json) (eq (reviewnator-github--state json) 'closed))))
    (if callback
        (reviewnator-github--api
         path
         (lambda (json error)
           (cond (error (funcall callback nil error))
                 ((funcall closed-p json)
                  (reviewnator-github--api
                   issue-path
                   (lambda (issue error)
                     (funcall callback
                              (and (not error) (reviewnator-github-pull-request-facts
                                                workspace repo json issue))
                              error))))
                 (t (funcall callback
                             (reviewnator-github-pull-request-facts workspace repo json)
                             nil)))))
      (let ((json (reviewnator-github--api path)))
        (reviewnator-github-pull-request-facts
         workspace repo json
         (and (funcall closed-p json) (reviewnator-github--api issue-path)))))))

(cl-defmethod reviewnator-host-current-user ((_host (eql github)))
  "Return the id of the GitHub user, `.id' of `GET /user', a number."
  (alist-get 'id (reviewnator-github--api "/user")))

(cl-defmethod reviewnator-host-check ((_host (eql github)) _workspace _repo id facts)
  "Refuse pull request ID in a state reviewnator does not know.
FACTS are its facts.  A pull request from a fork, even a deleted one,
is accepted: its source is fetched from `refs/pull/<id>/head' of the
base repository."
  (reviewnator-host-check-state 'github id facts))

(cl-defmethod reviewnator-host-capabilities ((_host (eql github)))
  "Return the capabilities of GitHub.
A verdict publishes the reviewer's draft comments with it, and waiting
drafts block a published comment."
  (list :publish-drafts t :drafts-block-publishing t))

;; Close can be undone on GitHub, unlike Bitbucket's Decline.
(cl-defmethod reviewnator-host-verdicts ((_host (eql github)))
  "Return the verdicts of GitHub: Approve, Request changes, Comment, Close."
  '((:verdict approve :label "Approve" :report "approved")
    (:verdict request-changes :label "Request changes" :report "changes requested")
    (:verdict comment :label "Comment" :report "commented")
    (:verdict close :label "Close" :report "closed"
              :confirm "Close #%s? It can be reopened on GitHub. ")))

(provide 'reviewnator-github)
;;; reviewnator-github.el ends here
