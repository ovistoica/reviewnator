;;; reviewnator-github-open-test.el --- GitHub reviews on the fixture -*- lexical-binding: t; -*-

;;; Commentary:

;; `reviewnator-open' on a GitHub link, with the real GitHub adapter and
;; the git fixture; `reviewnator-github--api' answers from memory.  The
;; fixture's `origin' plays GitHub: it holds `refs/pull/1/head', and the
;; reviewer's clone reaches it by a URL that ends in `fixture/repo.git'.

;;; Code:

(require 'buttercup)
(require 'reviewnator)
(require 'reviewnator-fixture
         (expand-file-name "reviewnator-fixture"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defvar projectile-known-projects)

(defconst reviewnator-github-open-test--link "https://github.com/fixture/repo/pull/1/files"
  "A link of the fixture's pull request on GitHub, with a path after the number.")

(defun reviewnator-github-open-test--pull (fixture &rest fields)
  "Return the JSON of `GET /repos/fixture/repo/pulls/1' for FIXTURE.
Its head is the agent's tip of the source branch, its author the user
id 1.  FIELDS is an alist of top-level keys that replace those."
  (let ((json (list (cons 'title "The fixture pull request")
                    (cons 'body "Changes for the fixture.")
                    (cons 'state "open")
                    (cons 'merged nil)
                    (list 'user (cons 'login "agent") (cons 'id 1))
                    (list 'head (cons 'ref (plist-get fixture :source))
                          (cons 'sha (reviewnator-fixture-git (plist-get fixture :agent)
                                                            "rev-parse"
                                                            (plist-get fixture :source)))
                          (list 'repo (cons 'full_name "fixture/repo")))
                    (list 'base (cons 'ref "main")
                          (cons 'sha (reviewnator-fixture-git (plist-get fixture :agent)
                                                            "rev-parse" "main"))
                          (list 'repo (cons 'full_name "fixture/repo"))))))
    (dolist (field fields json)
      (setf (alist-get (car field) json) (cdr field)))))

(defun reviewnator-github-open-test--serve (pull user)
  "Make `reviewnator-github--api' answer the fixture's pull request with PULL.
`GET /user' answers USER as the id; `GET .../issues/1' a closing by
`ann'.  A call with a callback gets its answer through it."
  (spy-on 'reviewnator-github--api
          :and-call-fake
          (lambda (path &optional callback &rest _)
            (let ((json (pcase path
                          ("/repos/fixture/repo/pulls/1" (funcall pull))
                          ("/repos/fixture/repo/issues/1" '((closed_by (login . "ann"))))
                          ("/user" `((id . ,user)))
                          (_ (error "Unexpected path %s" path)))))
              (if callback (progn (funcall callback json nil) nil) json)))))

(defun reviewnator-github-open-test--push-pull-ref (fixture)
  "Let FIXTURE's agent push its source branch to `refs/pull/1/head' of origin."
  (reviewnator-fixture-git (plist-get fixture :agent) "push" "-q" "-f" "origin"
                         (concat (plist-get fixture :source) ":refs/pull/1/head")))

(defconst reviewnator-github-open-test--pending
  '((id . "PRR_new") (fullDatabaseId . "3591230000") (body . "") (comments (totalCount . 1)))
  "The pending review the posting test adds.")

(defconst reviewnator-github-open-test--thread-link
  "https://github.com/fixture/repo/pull/1#discussion_r4974647936"
  "The link of the draft thread the posting test adds.")

(defun reviewnator-github-open-test--answer-graphql (query variables record pending)
  "Return GitHub's answer to the GraphQL QUERY with VARIABLES.
A mutation calls RECORD with VARIABLES.  The pending review query
answers `reviewnator-github-open-test--pending' when PENDING is
non-nil, else no pending review."
  (let ((case-fold-search nil))
    (cond
     ((string-match-p "addPullRequestReviewThread" query)
      (funcall record variables)
      `((data (addPullRequestReviewThread
               (thread (comments (nodes ((fullDatabaseId . "4974647936")
                                         (url . ,reviewnator-github-open-test--thread-link)))))))))
     ((string-match-p "addPullRequestReview" query)
      (funcall record variables)
      `((data (addPullRequestReview (pullRequestReview ,@reviewnator-github-open-test--pending)))))
     ((string-match-p "updatePullRequestReview" query)
      (funcall record variables)
      '((data (updatePullRequestReview (pullRequestReview (id . "PRR_new"))))))
     (t
      (let ((nodes (when pending (list reviewnator-github-open-test--pending))))
        `((data (repository (pullRequest (id . "PR_node") (reviews (nodes ,@nodes)))))))))))

(defun reviewnator-github-open-test--add-draft (git-dir)
  "Add a note to the review of GIT-DIR, posted as a draft that waits on GitHub."
  (let ((note (reviewnator-notes-add git-dir '(:origin general :instruction "Overall fine."))))
    (reviewnator-notes-mark-one-sent
     git-dir (plist-get note :id) (list :batch 1 :number 1 :time "2026-12-18T10:00:00+02:00"
                      :target 'github :target-title "GitHub (drafts)"
                      :comment-id "3591230000"
                      :comment-link "https://github.com/fixture/repo/pull/1" :pending t))))

(defun reviewnator-github-open-test--spy-api (pull pending rest)
  "Make `reviewnator-github--api' answer a verdict's calls.
`GET .../pulls/1' answers PULL; the pending review query answers
`reviewnator-github-open-test--pending' when PENDING is non-nil, else
none.  Another REST call is passed to REST as (PATH METHOD BODY), and
REST's value is the answer; a mutation is an error."
  (spy-on 'reviewnator-github--api
          :and-call-fake
          (lambda (path &optional _callback method body)
            (cond ((equal path "graphql")
                   (let ((json (json-parse-string body :object-type 'alist)))
                     (reviewnator-github-open-test--answer-graphql
                      (alist-get 'query json) (alist-get 'variables json)
                      (lambda (variables) (error "Unexpected mutation %S" variables))
                      pending)))
                  ((and (equal path "/repos/fixture/repo/pulls/1") (null method)) pull)
                  (t (funcall rest (list path method body)))))))

(describe "A GitHub pull request"
  :var (fixture clone worktree)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (reviewnator-fixture-create)
          clone (file-name-as-directory (plist-get fixture :clone))
          worktree (reviewnator-git-worktree-directory clone 1))
    (reviewnator-fixture-with-environment
     ;; GitHub keeps refs/pull/1/head; the source branch is gone.
     (reviewnator-github-open-test--push-pull-ref fixture)
     (reviewnator-fixture-git (plist-get fixture :agent) "push" "-q" "origin" "--delete"
                            (plist-get fixture :source))
     (let ((github (expand-file-name "fixture/repo.git" (plist-get fixture :root))))
       (make-directory (file-name-directory github))
       (make-symbolic-link (plist-get fixture :origin) github)
       (reviewnator-fixture-git clone "remote" "set-url" "origin" github)))
    (spy-on 'reviewnator-magit-show)
    (spy-on 'reviewnator-bitbucket--api)
    (spy-on 'message))
  (after-each
    (when fixture (reviewnator-fixture-delete fixture)))

  (it "is read by default"
    (expect reviewnator-hosts :to-equal '(bitbucket github)))

  (it "opens as a peer review, fetched from refs/pull/1/head, then refreshes and undoes"
    (reviewnator-fixture-with-environment
     (let* ((reviewnator-clone-directories nil)
            (projectile-known-projects (list clone))
            (agent (plist-get fixture :agent))
            (first-tip (reviewnator-fixture-git agent "rev-parse" reviewnator-fixture-source)))
       (reviewnator-github-open-test--serve
        (lambda () (reviewnator-github-open-test--pull fixture)) 2)
       (reviewnator-open reviewnator-github-open-test--link)
       (expect 'reviewnator-magit-show :to-have-been-called-with worktree)
       (let ((state (reviewnator-git-read-state (reviewnator-git-state-file worktree))))
         (expect (plist-get state :host) :to-be 'github)
         (expect (plist-get state :link) :to-equal "https://github.com/fixture/repo/pull/1")
         (expect (plist-get state :kind) :to-be 'peer)
         (expect (plist-get state :remote) :to-equal "origin")
         (expect (plist-get state :state) :to-be 'open))
       (expect (reviewnator-fixture-git clone "rev-parse" "refs/reviewnator/1/tip")
               :to-equal first-tip)
       (expect 'reviewnator-bitbucket--api :not :to-have-been-called)
       ;; The agent pushes again; GitHub moves refs/pull/1/head.
       (reviewnator-fixture-agent-push fixture 'commit-on-top)
       (reviewnator-github-open-test--push-pull-ref fixture)
       (let ((default-directory worktree))
         (reviewnator-refresh))
       (expect (reviewnator-fixture-git clone "rev-parse" "refs/reviewnator/1/tip")
               :to-equal (reviewnator-fixture-git agent "rev-parse" reviewnator-fixture-source))
       (expect (reviewnator-fixture-git worktree "diff" "--name-only")
               :to-match "added-later.txt")
       (spy-on 'yes-or-no-p :and-return-value t)
       (let ((default-directory worktree))
         (reviewnator-undo-refresh))
       (expect (reviewnator-fixture-git clone "rev-parse" "refs/reviewnator/1/tip")
               :to-equal first-tip))))

  (it "opens the reviewer's own pull request as an agent review"
    (reviewnator-fixture-with-environment
     (let ((reviewnator-clone-directories nil)
           (projectile-known-projects (list clone)))
       (reviewnator-github-open-test--serve
        (lambda () (reviewnator-github-open-test--pull fixture)) 1)
       (reviewnator-open reviewnator-github-open-test--link)
       (expect (plist-get (reviewnator-git-read-state (reviewnator-git-state-file worktree))
                          :kind)
               :to-be 'agent))))

  (it "opens someone else's pull request from a fork as a peer review, and refreshes it"
    (reviewnator-fixture-with-environment
     (let* ((reviewnator-clone-directories nil)
            (projectile-known-projects (list clone))
            (agent (plist-get fixture :agent))
            (head (lambda ()
                    `(head (ref . "fix")
                           (sha . ,(reviewnator-fixture-git agent "rev-parse"
                                                          reviewnator-fixture-source))
                           (repo (full_name . "someone/repo"))))))
       (reviewnator-github-open-test--serve
        (lambda () (reviewnator-github-open-test--pull fixture (funcall head))) 2)
       (spy-on 'completing-read)
       (reviewnator-open reviewnator-github-open-test--link)
       (expect 'completing-read :not :to-have-been-called)
       (let ((state (reviewnator-git-read-state (reviewnator-git-state-file worktree))))
         (expect (plist-get state :kind) :to-be 'peer)
         (expect (plist-get state :source) :to-equal "fix"))
       (expect (reviewnator-fixture-git clone "rev-parse" "refs/reviewnator/1/tip")
               :to-equal (reviewnator-fixture-git agent "rev-parse" reviewnator-fixture-source))
       (reviewnator-fixture-agent-push fixture 'commit-on-top)
       (reviewnator-github-open-test--push-pull-ref fixture)
       (let ((default-directory worktree))
         (reviewnator-refresh))
       (expect (reviewnator-fixture-git clone "rev-parse" "refs/reviewnator/1/tip")
               :to-equal (reviewnator-fixture-git agent "rev-parse" reviewnator-fixture-source)))))

  (it "asks the kind of the reviewer's own pull request from a deleted fork"
    (reviewnator-fixture-with-environment
     (let* ((reviewnator-clone-directories nil)
            (projectile-known-projects (list clone))
            (agent (plist-get fixture :agent))
            (head `(head (ref . ,reviewnator-fixture-source)
                         (sha . ,(reviewnator-fixture-git agent "rev-parse"
                                                        reviewnator-fixture-source))
                         (repo))))
       (reviewnator-github-open-test--serve
        (lambda () (reviewnator-github-open-test--pull fixture head)) 1)
       ;; RET takes the default.
       (spy-on 'completing-read :and-call-fake
               (lambda (_prompt _collection &optional _pred _require _initial _hist default)
                 default))
       (reviewnator-open reviewnator-github-open-test--link)
       (expect (car (spy-calls-args-for 'completing-read 0)) :to-equal "Kind of review #1: ")
       (expect (plist-get (reviewnator-git-read-state (reviewnator-git-state-file worktree))
                          :kind)
               :to-be 'agent)
       (expect (reviewnator-fixture-git clone "rev-parse" "refs/reviewnator/1/tip")
               :to-equal (reviewnator-fixture-git agent "rev-parse" reviewnator-fixture-source))
       ;; The implementing worktree is a worktree of the clone on the
       ;; source branch, as for any pull request.
       (expect (reviewnator--implementing-worktree worktree)
               :to-throw 'user-error
               (list (format "No implementing worktree for %s" reviewnator-fixture-source)))
       (let ((implementing (expand-file-name "implementing" (plist-get fixture :root))))
         (reviewnator-fixture-git clone "worktree" "add" "-q" "-b" reviewnator-fixture-source
                                implementing "refs/reviewnator/1/tip")
         (with-temp-file (expand-file-name "edited.txt" implementing)
           (insert "changed\n"))
         (expect (reviewnator--implementing-worktree worktree)
                 :to-equal (file-name-as-directory implementing))
         (expect (reviewnator-implementing-check-text worktree)
                 :to-equal "The implementing worktree has uncommitted changes.")))))

  (it "says in the background when the pull request has new commits"
    (reviewnator-fixture-with-environment
     (let ((reviewnator-clone-directories nil)
           (projectile-known-projects (list clone))
           (pull (reviewnator-github-open-test--pull fixture)))
       (reviewnator-github-open-test--serve (lambda () pull) 2)
       (reviewnator-open reviewnator-github-open-test--link)
       (setq pull (reviewnator-github-open-test--pull
                   fixture '(head (ref . "feature/the-pr")
                                  (sha . "0123456789abcdef0123456789abcdef01234567")
                                  (repo (full_name . "fixture/repo")))))
       (reviewnator--background-check worktree)
       (expect 'message :to-have-been-called-with
               "%s" "#1 has new commits. Type R to refresh."))))

  (it "posts a batch as drafts into a new pending review at the reviewed commit"
    (reviewnator-fixture-with-environment
     (let ((reviewnator-clone-directories nil)
           (projectile-known-projects (list clone))
           (pull (reviewnator-github-open-test--pull fixture))
           (mutations nil))
       (reviewnator-github-open-test--serve (lambda () pull) 2)
       (reviewnator-open reviewnator-github-open-test--link)
       (let* ((git-dir (reviewnator-git-dir worktree))
              (tip (reviewnator-fixture-git clone "rev-parse" "refs/reviewnator/1/tip")))
         (reviewnator-notes-add git-dir `(:origin stock-hunk :side new :file "edited.txt"
                                                :status modified :lines (5 . 5)
                                                :code "edited line 5 CHANGED BY PR\n"
                                                :instruction "Fix five." :commit ,tip))
         (reviewnator-notes-add git-dir '(:origin general :instruction "Overall fine."))
         (spy-on 'completing-read :and-return-value "Post as drafts")
         (spy-on 'reviewnator-github--api
                 :and-call-fake
                 (lambda (path &optional _callback _method body)
                   (if (equal path "graphql")
                       (let ((json (json-parse-string body :object-type 'alist)))
                         (reviewnator-github-open-test--answer-graphql
                          (alist-get 'query json) (alist-get 'variables json)
                          (lambda (variables) (push variables mutations))
                          mutations))
                     pull)))
         (let ((default-directory worktree))
           (expect (reviewnator-post-batch (reviewnator--current-review))
                   :to-equal '(:mode drafts :batch 1)))
         (expect (reverse mutations)
                 :to-equal `(((pullRequestId . "PR_node") (commitOID . ,tip))
                             ((id . "PRR_new") (body . "Overall fine."))
                             ((input (pullRequestReviewId . "PRR_new") (body . "Fix five.")
                                     (path . "edited.txt") (line . 5) (side . "RIGHT")))))
         (expect (mapcar (lambda (note)
                           (let ((sent (plist-get note :sent)))
                             (list (plist-get sent :target) (plist-get sent :target-title)
                                   (plist-get sent :comment-id) (plist-get sent :comment-link)
                                   (plist-get sent :pending))))
                         (seq-sort-by (lambda (note) (plist-get note :id)) #'<
                                      (plist-get (reviewnator-notes-read git-dir) :notes)))
                 :to-equal
                 '((github "GitHub (drafts)" "4974647936"
                           "https://github.com/fixture/repo/pull/1#discussion_r4974647936" t)
                   (github "GitHub (drafts)" "3591230000"
                           "https://github.com/fixture/repo/pull/1" t)))))))

  (it "refuses to publish now while drafts wait in the pending review"
    (reviewnator-fixture-with-environment
     (let ((reviewnator-clone-directories nil)
           (projectile-known-projects (list clone))
           (pull (reviewnator-github-open-test--pull fixture))
           (mutations nil))
       (reviewnator-github-open-test--serve (lambda () pull) 2)
       (reviewnator-open reviewnator-github-open-test--link)
       (reviewnator-notes-add (reviewnator-git-dir worktree)
                            '(:origin general :instruction "Overall fine."))
       (spy-on 'completing-read :and-return-value "Post and publish now")
       (spy-on 'reviewnator-github--api
               :and-call-fake
               (lambda (path &optional _callback _method body)
                 (if (equal path "graphql")
                     (let ((json (json-parse-string body :object-type 'alist)))
                       (reviewnator-github-open-test--answer-graphql
                        (alist-get 'query json) (alist-get 'variables json)
                        (lambda (variables) (push variables mutations))
                        t))
                   (if (equal path "/repos/fixture/repo/pulls/1")
                       pull
                     (error "Unexpected path %s" path)))))
       (let ((default-directory worktree))
         (expect (reviewnator-post-batch (reviewnator--current-review))
                 :to-throw 'user-error
                 (list (concat "#1 has 1 draft comment waiting on GitHub. Post as drafts,"
                               " or publish them with C-c r V, Comment."))))
       (expect mutations :to-be nil))))

  (it "publishes the waiting drafts with Comment at finish, then removes the worktree"
    (reviewnator-fixture-with-environment
     (let ((reviewnator-clone-directories nil)
           (projectile-known-projects (list clone))
           (pull (reviewnator-github-open-test--pull fixture)))
       (reviewnator-github-open-test--serve (lambda () pull) 2)
       (reviewnator-open reviewnator-github-open-test--link)
       (let ((git-dir (reviewnator-git-dir worktree))
             (rest nil))
         (reviewnator-github-open-test--add-draft git-dir)
         (spy-on 'yes-or-no-p :and-return-value t)
         (spy-on 'completing-read :and-return-value "Comment")
         (spy-on 'display-warning)
         (reviewnator-github-open-test--spy-api pull t (lambda (call) (push call rest)))
         (expect (reviewnator-finish-review (list :git-dir git-dir :worktree worktree))
                 :to-equal (file-name-as-directory worktree))
         (expect rest :to-equal
                 '(("/repos/fixture/repo/pulls/1/reviews/3591230000/events" "POST"
                    "{\"event\":\"COMMENT\"}")))
         (expect (file-directory-p worktree) :to-be nil)
         (expect 'message :to-have-been-called-with "#%s %s" 1 "commented")))))

  (it "keeps the worktree when GitHub refuses the verdict at finish"
    (reviewnator-fixture-with-environment
     (let ((reviewnator-clone-directories nil)
           (projectile-known-projects (list clone))
           (pull (reviewnator-github-open-test--pull fixture)))
       (reviewnator-github-open-test--serve (lambda () pull) 2)
       (reviewnator-open reviewnator-github-open-test--link)
       (let ((git-dir (reviewnator-git-dir worktree)))
         (reviewnator-github-open-test--add-draft git-dir)
         (spy-on 'yes-or-no-p :and-return-value t)
         (spy-on 'completing-read :and-return-value "Approve")
         (reviewnator-github-open-test--spy-api
          pull t (lambda (call)
                   (signal 'reviewnator-github-error
                           (list :kind 'other
                                 :err (concat "gh: Unprocessable Entity (HTTP 422): Could not"
                                              " approve for pull request review. Can not"
                                              " approve your own pull request")
                                 :path (car call)))))
         (expect (reviewnator-finish-review (list :git-dir git-dir :worktree worktree))
                 :to-throw 'user-error
                 (list (concat "#1: verdict failed: gh: Unprocessable Entity (HTTP 422):"
                               " Could not approve for pull request review. Can not approve"
                               " your own pull request")))
         (expect (file-directory-p worktree) :to-be-truthy)
         (expect (plist-get (plist-get (car (plist-get (reviewnator-notes-read git-dir) :notes))
                                       :sent)
                            :pending)
                 :to-be t)))))

  (it "publishes the waiting drafts with C-c r V, Comment, and marks them published"
    (reviewnator-fixture-with-environment
     (let ((reviewnator-clone-directories nil)
           (projectile-known-projects (list clone))
           (pull (reviewnator-github-open-test--pull fixture))
           (rest nil))
       (reviewnator-github-open-test--serve (lambda () pull) 2)
       (reviewnator-open reviewnator-github-open-test--link)
       (let ((git-dir (reviewnator-git-dir worktree)))
         (reviewnator-github-open-test--add-draft git-dir)
         (spy-on 'completing-read :and-return-value "Comment")
         (reviewnator-github-open-test--spy-api pull t (lambda (call) (push call rest)))
         (let ((default-directory worktree))
           (expect (reviewnator-verdict) :to-be 'comment))
         (expect rest :to-equal
                 '(("/repos/fixture/repo/pulls/1/reviews/3591230000/events" "POST"
                    "{\"event\":\"COMMENT\"}")))
         (let ((sent (plist-get (car (plist-get (reviewnator-notes-read git-dir) :notes))
                                :sent)))
           (expect (plist-get sent :comment-id) :to-equal "3591230000")
           (expect (plist-get sent :pending) :to-be nil))))))

  (it "approves at the reviewed commit with C-c r V when no review is pending"
    (reviewnator-fixture-with-environment
     (let ((reviewnator-clone-directories nil)
           (projectile-known-projects (list clone))
           (pull (reviewnator-github-open-test--pull fixture))
           (rest nil))
       (reviewnator-github-open-test--serve (lambda () pull) 2)
       (reviewnator-open reviewnator-github-open-test--link)
       (spy-on 'completing-read :and-return-value "Approve")
       (reviewnator-github-open-test--spy-api pull nil (lambda (call) (push call rest)))
       (let ((default-directory worktree))
         (reviewnator-verdict))
       (expect rest :to-equal
               `(("/repos/fixture/repo/pulls/1/reviews" "POST"
                  ,(format "{\"commit_id\":\"%s\",\"event\":\"APPROVE\"}"
                           (reviewnator-fixture-git clone "rev-parse"
                                                  "refs/reviewnator/1/tip"))))))))

  (it "opens a closed pull request as GitHub last showed it"
    (reviewnator-fixture-with-environment
     (let* ((reviewnator-clone-directories nil)
            (projectile-known-projects (list clone))
            ;; The destination branch is gone too: only its SHA is fetched.
            (base `(base (ref . "gone-base")
                         (sha . ,(reviewnator-fixture-git (plist-get fixture :agent)
                                                        "rev-parse" "main"))
                         (repo (full_name . "fixture/repo")))))
       (reviewnator-github-open-test--serve
        (lambda () (reviewnator-github-open-test--pull fixture '(state . "closed") base)) 2)
       (reviewnator-open reviewnator-github-open-test--link)
       (expect (plist-get (reviewnator-git-read-state (reviewnator-git-state-file worktree))
                          :state)
               :to-be 'closed)
       (expect (reviewnator-fixture-git clone "rev-parse" "refs/reviewnator/1/dest")
               :to-equal (reviewnator-fixture-git (plist-get fixture :agent)
                                                "rev-parse" "main"))
       (reviewnator--background-check worktree)
       (expect 'message :to-have-been-called-with "%s" "#1 was closed by ann.")))))

(provide 'reviewnator-github-open-test)
;;; reviewnator-github-open-test.el ends here
