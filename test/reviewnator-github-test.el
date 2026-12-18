;;; reviewnator-github-test.el --- Tests of the GitHub adapter -*- lexical-binding: t; -*-

;;; Commentary:

;; Link parsing, the facts of a pull request, the sorting of `gh' errors,
;; and the adapter's calls with `reviewnator-github--api' spied on.  The
;; `gh' outputs come from facts.md, "Live checks of GitHub's review API".

;;; Code:

(require 'buttercup)
(require 'reviewnator-github)

(describe "reviewnator-host-parse-link on GitHub"
  (it "reads the owner, repository and number of a pull request link"
    (expect (reviewnator-host-parse-link
             'github "https://github.com/ovistoica/little-wave-playhouse/pull/1")
            :to-equal '(:workspace "ovistoica" :repo "little-wave-playhouse" :id 1)))

  (it "accepts a trailing path, query or fragment"
    (dolist (link '("https://github.com/owner/repo/pull/42/files"
                    "https://github.com/owner/repo/pull/42/commits"
                    "https://github.com/owner/repo/pull/42/"
                    "https://github.com/owner/repo/pull/42?w=1"
                    "https://github.com/owner/repo/pull/42#discussion_r4974647936"
                    "  https://github.com/owner/repo/pull/42\n"))
      (expect (reviewnator-host-parse-link 'github link)
              :to-equal '(:workspace "owner" :repo "repo" :id 42))))

  (it "returns nil for anything else"
    (dolist (text '(""
                    "42"
                    "https://github.com/owner/repo"
                    "https://github.com/owner/repo/pull/"
                    "https://github.com/owner/repo/pull/abc"
                    "https://github.com/owner/repo/pull/42abc"
                    "https://github.com/owner/repo/issues/42"
                    "https://github.com/owner/repo/pulls/42"
                    "https://github.com.evil.com/owner/repo/pull/1"
                    "https://bitbucket.org/owner/repo/pull-requests/42"
                    "see https://github.com/owner/repo/pull/42"))
      (expect (reviewnator-host-parse-link 'github text) :to-be nil))))

(describe "reviewnator-host-link on GitHub"
  (it "returns the canonical link of a pull request"
    (expect (reviewnator-host-link 'github "owner" "repo" 42)
            :to-equal "https://github.com/owner/repo/pull/42")))

(describe "reviewnator-host-remote-names-p on GitHub"
  (it "is non-nil for an SSH or HTTPS remote that names the repository"
    (dolist (url '("git@github.com:owner/repo.git"
                   "git@github.com:Owner/Repo"
                   "ssh://git@github.com/owner/repo.git"
                   "https://github.com/owner/repo.git"
                   "https://github.com/owner/repo/"))
      (expect (reviewnator-host-remote-names-p 'github url "owner" "repo") :to-be-truthy)))

  (it "is nil for another repository"
    (dolist (url '("git@github.com:me/repo.git"
                   "git@github.com:owner/repo-old.git"
                   "https://github.com/xowner/repo"))
      (expect (reviewnator-host-remote-names-p 'github url "owner" "repo")
              :not :to-be-truthy))))

(defun reviewnator-github-test--pull (&rest fields)
  "Return the JSON of `GET /repos/owner/repo/pulls/7', with FIELDS replaced.
FIELDS is an alist of top-level keys.  The rest is as GitHub answers for
an open pull request from a branch of the same repository (facts.md)."
  (let ((json (copy-tree
               '((number . 7)
                 (title . "Add the thing")
                 (body . "Line one\nLine two")
                 (state . "open")
                 (draft)
                 (merged)
                 (merged_by)
                 (user (login . "ovistoica") (id . 16940343))
                 (head (ref . "reviewnator-test")
                       (sha . "f98599902f02d596e4df25a4ff03fb261ea124c0")
                       (repo (full_name . "owner/repo")))
                 (base (ref . "main")
                       (sha . "23041507ec7d369a0e02be1de94c744017cdacc9")
                       (repo (full_name . "owner/repo")))))))
    (dolist (field fields json)
      (setf (alist-get (car field) json) (cdr field)))))

(describe "reviewnator-github-pull-request-facts"
  (it "maps an open pull request to the facts plist"
    (expect (reviewnator-github-pull-request-facts "owner" "repo" (reviewnator-github-test--pull))
            :to-equal '(:title "Add the thing"
                               :author "ovistoica"
                               :author-id 16940343
                               :description "Line one\nLine two"
                               :state open
                               :source "reviewnator-test"
                               :destination "main"
                               :source-hash "f98599902f02d596e4df25a4ff03fb261ea124c0"
                               :destination-hash "23041507ec7d369a0e02be1de94c744017cdacc9"
                               :source-repository "owner/repo"
                               :from-fork nil
                               :closed-by nil)))

  (it "reads a draft pull request as open"
    (expect (plist-get (reviewnator-github-pull-request-facts
                        "owner" "repo" (reviewnator-github-test--pull '(draft . t)))
                       :state)
            :to-be 'open))

  (it "reads a merged pull request as merged, by who merged it"
    (let ((facts (reviewnator-github-pull-request-facts
                  "owner" "repo"
                  (reviewnator-github-test--pull '(state . "closed") '(merged . t)
                                               '(merged_by (login . "ann"))))))
      (expect (plist-get facts :state) :to-be 'merged)
      (expect (plist-get facts :closed-by) :to-equal "ann")))

  (it "reads a closed pull request as closed, by the closed_by of its issue"
    ;; facts.md, live check 7: a closed pull request has merged false and
    ;; merged_by null; its issue has closed_by.
    (let ((facts (reviewnator-github-pull-request-facts
                  "owner" "repo" (reviewnator-github-test--pull '(state . "closed"))
                  '((state . "closed") (closed_by (login . "ovistoica"))))))
      (expect (plist-get facts :state) :to-be 'closed)
      (expect (plist-get facts :closed-by) :to-equal "ovistoica")))

  (it "keeps a state it does not know as its string"
    (expect (plist-get (reviewnator-github-pull-request-facts
                        "owner" "repo" (reviewnator-github-test--pull '(state . "weird")))
                       :state)
            :to-equal "weird"))

  (it "says a pull request from another repository is from a fork"
    (let ((facts (reviewnator-github-pull-request-facts
                  "owner" "repo"
                  (reviewnator-github-test--pull
                   '(head (ref . "fix") (sha . "f98599902f02d596e4df25a4ff03fb261ea124c0")
                          (repo (full_name . "someone/repo")))))))
      (expect (plist-get facts :source-repository) :to-equal "someone/repo")
      (expect (plist-get facts :from-fork) :to-be-truthy)))

  (it "compares the source repository without case"
    (expect (plist-get (reviewnator-github-pull-request-facts "Owner" "Repo"
                                                            (reviewnator-github-test--pull))
                       :from-fork)
            :to-be nil))

  (it "says a pull request whose fork was deleted is from a fork"
    (let ((facts (reviewnator-github-pull-request-facts
                  "owner" "repo"
                  (reviewnator-github-test--pull
                   '(head (ref . "fix") (sha . "f98599902f02d596e4df25a4ff03fb261ea124c0")
                          (repo))))))
      (expect (plist-get facts :source-repository) :to-be nil)
      (expect (plist-get facts :from-fork) :to-be-truthy))))

(describe "The GitHub state names"
  (it "says open, merged and closed"
    (expect (mapcar (apply-partially #'reviewnator-host-state-name 'github)
                    '(open merged closed))
            :to-equal '("open" "merged" "closed"))))

;; The outputs of `gh api' on failure: its standard error and its standard
;; output (the JSON body).  From facts.md, live checks 4, 5 and 8, and a
;; read of a pull request that does not exist.
(defconst reviewnator-github-test--failures
  `((rest-404
     "gh: Not Found (HTTP 404)\n"
     ,(concat "{\"message\":\"Not Found\",\"documentation_url\":"
              "\"https://docs.github.com/rest/pulls/pulls#get-a-pull-request\","
              "\"status\":\"404\"}"))
    (rest-403
     "gh: Resource not accessible by personal access token (HTTP 403)\n"
     ,(concat "{\"message\":\"Resource not accessible by personal access token\","
              "\"status\":\"403\"}"))
    (pending-422
     "gh: Validation Failed (HTTP 422)\n"
     ,(concat "{\"message\":\"Validation Failed\",\"errors\":[{\"resource\":"
              "\"PullRequestReview\",\"code\":\"custom\",\"field\":\"user_id\",\"message\":"
              "\"user_id can only have one pending review per pull request\"}],"
              "\"documentation_url\":\"https://docs.github.com/rest\",\"status\":\"422\"}"))
    (line-422
     "gh: Validation Failed (HTTP 422)\n"
     ,(concat "{\"message\":\"Validation Failed\",\"errors\":[{\"resource\":"
              "\"PullRequestReviewComment\",\"code\":\"custom\",\"field\":"
              "\"pull_request_review_thread.line\",\"message\":\"could not be resolved\"}],"
              "\"status\":\"422\"}"))
    (own-422
     "gh: Unprocessable Entity (HTTP 422)\n"
     ,(concat "{\"message\":\"Unprocessable Entity\",\"errors\":[\"Could not approve for "
              "pull request review. Can not approve your own pull request\"],"
              "\"status\":\"422\"}"))
    (empty-422
     "gh: Unprocessable Entity (HTTP 422)\n"
     "{\"message\":\"Unprocessable Entity\",\"errors\":[\"\"],\"status\":\"422\"}")
    (graphql-not-found
     "gh: Could not resolve to a PullRequest with the number of 999.\n"
     ,(concat "{\"data\":{\"repository\":{\"pullRequest\":null}},\"errors\":[{\"type\":"
              "\"NOT_FOUND\",\"path\":[\"repository\",\"pullRequest\"],\"locations\":"
              "[{\"line\":1,\"column\":40}],\"message\":\"Could not resolve to a PullRequest "
              "with the number of 999.\"}]}"))
    (network
     ,(concat "error connecting to api.github.com\n"
              "check your internet connection or https://githubstatus.com\n")
     ""))
  "Alist from a name to the standard error and output of a failed `gh api'.")

(defun reviewnator-github-test--failure (name)
  "Return the :err of the failed `gh api' NAME of `reviewnator-github-test--failures'."
  (apply #'reviewnator-github-error-text (alist-get name reviewnator-github-test--failures)))

(describe "reviewnator-github-error-text"
  (it "keeps the standard error line of a REST error"
    (expect (reviewnator-github-test--failure 'rest-404) :to-equal "gh: Not Found (HTTP 404)"))

  (it "adds the field and message of each error object of the body"
    (expect (reviewnator-github-test--failure 'pending-422)
            :to-equal (concat "gh: Validation Failed (HTTP 422): user_id: user_id can only "
                              "have one pending review per pull request"))
    (expect (reviewnator-github-test--failure 'line-422)
            :to-equal (concat "gh: Validation Failed (HTTP 422): "
                              "pull_request_review_thread.line: could not be resolved")))

  (it "adds an error that is a plain string, and skips an empty one"
    (expect (reviewnator-github-test--failure 'own-422)
            :to-equal (concat "gh: Unprocessable Entity (HTTP 422): Could not approve for "
                              "pull request review. Can not approve your own pull request"))
    (expect (reviewnator-github-test--failure 'empty-422)
            :to-equal "gh: Unprocessable Entity (HTTP 422)"))

  (it "joins several errors, and adds a message that the standard error lacks"
    (expect (reviewnator-github-error-text
             "gh: oops (HTTP 422)\n"
             "{\"message\":\"Validation Failed\",\"errors\":[\"one\",{\"message\":\"two\"}]}")
            :to-equal "gh: oops (HTTP 422): Validation Failed: one; two"))

  (it "says a GraphQL error once"
    (expect (reviewnator-github-test--failure 'graphql-not-found)
            :to-equal "gh: Could not resolve to a PullRequest with the number of 999."))

  (it "keeps the first line of an error with no JSON body"
    (expect (reviewnator-github-test--failure 'network)
            :to-equal "error connecting to api.github.com")
    (expect (reviewnator-github-error-text "" "not json") :to-equal "")))

(describe "reviewnator-github-error-kind"
  (it "sorts each error into its kind"
    (dolist (case `((not-found . ,(reviewnator-github-test--failure 'rest-404))
                    (not-found . ,(reviewnator-github-test--failure 'graphql-not-found))
                    (no-access . ,(reviewnator-github-test--failure 'rest-403))
                    (no-access . "gh: Bad credentials (HTTP 401)")
                    (other . ,(reviewnator-github-test--failure 'pending-422))
                    (network . ,(reviewnator-github-test--failure 'network))
                    (network . ,(concat "ssh: Could not resolve hostname github.com: "
                                        "Name or service not known\n"
                                        "fatal: Could not read from remote repository.\n"))
                    (timeout . "gh timed out after 15 s")
                    (source-branch-gone . "fatal: couldn't find remote ref refs/pull/7/head\n")
                    (other . "fatal: bad object 1234\n")
                    (other . "")))
      (expect (cons (reviewnator-github-error-kind (cdr case)) (cdr case)) :to-equal case))))

(describe "reviewnator-host-error-message on GitHub"
  (it "words each kind with GitHub"
    (expect (reviewnator-host-error-message 'github 7 "GitHub request"
                                          (reviewnator-github-test--failure 'rest-404))
            :to-equal "#7: pull request not found on GitHub: gh: Not Found (HTTP 404)")
    (expect (reviewnator-host-error-message 'github 7 "GitHub request"
                                          (reviewnator-github-test--failure 'rest-403))
            :to-equal (concat "#7: no access to the repository on GitHub: gh: Resource not "
                              "accessible by personal access token (HTTP 403)"))
    (expect (reviewnator-host-error-message 'github 7 "fetch"
                                          "fatal: couldn't find remote ref refs/pull/7/head\n")
            :to-equal "#7: refs/pull/7/head is gone from GitHub")
    (expect (reviewnator-host-error-message 'github 7 "GitHub request" "gh timed out after 15 s")
            :to-equal "#7: GitHub request timed out: gh timed out after 15 s")
    (expect (reviewnator-host-error-message 'github 7 "GitHub request"
                                          (reviewnator-github-test--failure 'pending-422))
            :to-equal (concat "#7: GitHub request failed: gh: Validation Failed (HTTP 422): "
                              "user_id: user_id can only have one pending review per pull "
                              "request"))
    (expect (reviewnator-host-error-message 'github 7 "fetch" "")
            :to-equal "#7: fetch failed: no error output")))

(defun reviewnator-github-test--serve (&rest answers)
  "Make `reviewnator-github--api' answer each path of ANSWERS with its JSON.
ANSWERS is a plist from a path to its JSON.  Calls with a callback get
the answer through it."
  (spy-on 'reviewnator-github--api
          :and-call-fake
          (lambda (path &optional callback &rest _)
            (let ((json (or (plist-get answers path #'equal)
                            (error "Unexpected path %s" path))))
              (if callback (progn (funcall callback json nil) nil) json)))))

(describe "The GitHub adapter"
  (it "reads the current user as the id of GET /user"
    (reviewnator-github-test--serve "/user" '((login . "ovistoica") (id . 16940343)))
    (expect (reviewnator-host-current-user 'github) :to-equal 16940343))

  (it "reads an open pull request with one call"
    (reviewnator-github-test--serve "/repos/owner/repo/pulls/7" (reviewnator-github-test--pull))
    (let ((facts (reviewnator-host-pull-request 'github "owner" "repo" 7)))
      (expect (plist-get facts :state) :to-be 'open)
      (expect (plist-get facts :author-id) :to-equal 16940343))
    (expect (spy-calls-count 'reviewnator-github--api) :to-equal 1))

  (it "reads who merged a merged pull request with no second call"
    (reviewnator-github-test--serve
     "/repos/owner/repo/pulls/7"
     (reviewnator-github-test--pull '(state . "closed") '(merged . t)
                                  '(merged_by (login . "ann"))))
    (expect (plist-get (reviewnator-host-pull-request 'github "owner" "repo" 7) :closed-by)
            :to-equal "ann")
    (expect (spy-calls-count 'reviewnator-github--api) :to-equal 1))

  (it "reads who closed a closed pull request from its issue, a second call"
    (reviewnator-github-test--serve
     "/repos/owner/repo/pulls/7" (reviewnator-github-test--pull '(state . "closed"))
     "/repos/owner/repo/issues/7" '((state . "closed") (closed_by (login . "ovistoica"))))
    (let ((facts (reviewnator-host-pull-request 'github "owner" "repo" 7)))
      (expect (plist-get facts :state) :to-be 'closed)
      (expect (plist-get facts :closed-by) :to-equal "ovistoica"))
    (expect (spy-calls-count 'reviewnator-github--api) :to-equal 2))

  (it "passes the facts of a closed pull request to the callback of an asynchronous read"
    (reviewnator-github-test--serve
     "/repos/owner/repo/pulls/7" (reviewnator-github-test--pull '(state . "closed"))
     "/repos/owner/repo/issues/7" '((closed_by (login . "ovistoica"))))
    (let (got)
      (reviewnator-host-pull-request 'github "owner" "repo" 7
                                   (lambda (facts error) (setq got (list facts error))))
      (expect (plist-get (car got) :closed-by) :to-equal "ovistoica")
      (expect (cadr got) :to-be nil)
      (expect (functionp (cadr (spy-calls-args-for 'reviewnator-github--api 1))) :to-be t)))

  (it "passes the error of an asynchronous read to the callback"
    (spy-on 'reviewnator-github--api
            :and-call-fake (lambda (path callback)
                             (funcall callback nil (list :kind 'not-found :err "gh: x"
                                                         :path path))))
    (let (got)
      (reviewnator-host-pull-request 'github "owner" "repo" 7
                                   (lambda (facts error) (setq got (list facts error))))
      (expect got :to-equal '(nil (:kind not-found :err "gh: x"
                                         :path "/repos/owner/repo/pulls/7")))))

  (it "fetches the source from refs/pull/N/head and the destination branch when open"
    (spy-on 'reviewnator-github--api)
    (expect (reviewnator-host-fetch-refspecs
             'github "owner" "repo" 7
             (reviewnator-github-pull-request-facts "owner" "repo"
                                                  (reviewnator-github-test--pull)))
            :to-equal '(:fetch-source "refs/pull/7/head" :fetch-destination nil))
    (expect 'reviewnator-github--api :not :to-have-been-called))

  (it "fetches the destination by the base SHA when merged or closed"
    (dolist (fields '(((state . "closed") (merged . t)) ((state . "closed"))))
      (expect (reviewnator-host-fetch-refspecs
               'github "owner" "repo" 7
               (reviewnator-github-pull-request-facts
                "owner" "repo" (apply #'reviewnator-github-test--pull fields)))
              :to-equal '(:fetch-source "refs/pull/7/head"
                          :fetch-destination "23041507ec7d369a0e02be1de94c744017cdacc9"))))

  (it "accepts an open, merged or closed pull request from a branch of the repository"
    (dolist (state '(open merged closed))
      (expect (reviewnator-host-check 'github "owner" "repo" 7
                                    (list :state state :source-repository "owner/repo"))
              :to-be nil)))

  (it "refuses a state it does not know"
    (expect (reviewnator-host-check 'github "owner" "repo" 7
                                  '(:state "weird" :source-repository "owner/repo"))
            :to-throw 'user-error
            '("#7 is weird. reviewnator knows only open, merged and closed pull requests.")))

  (it "accepts a pull request from a fork, and from a fork that was deleted"
    (dolist (state '(open merged closed))
      (expect (reviewnator-host-check 'github "owner" "repo" 7
                                    (list :state state :source-repository "someone/repo"
                                          :from-fork t))
              :to-be nil)
      (expect (reviewnator-host-check 'github "owner" "repo" 7
                                    (list :state state :source-repository nil :from-fork t))
              :to-be nil)))

  (it "fetches a pull request from a deleted fork from refs/pull of the base repository"
    (expect (reviewnator-host-fetch-refspecs
             'github "owner" "repo" 7
             (reviewnator-github-pull-request-facts
              "owner" "repo"
              (reviewnator-github-test--pull
               '(head (ref . "fix") (sha . "f98599902f02d596e4df25a4ff03fb261ea124c0")
                      (repo)))))
            :to-equal '(:fetch-source "refs/pull/7/head" :fetch-destination nil)))

  (it "has the capabilities of the spec"
    (expect (reviewnator-host-capabilities 'github)
            :to-equal '(:publish-drafts t :drafts-block-publishing t)))

  (it "offers GitHub's verdicts"
    (expect (mapcar (lambda (verdict) (plist-get verdict :label))
                    (reviewnator-host-verdicts 'github))
            :to-equal '("Approve" "Request changes" "Comment" "Close"))))

;;;; Verdict

(defconst reviewnator-github-test--reviewed "f98599902f02d596e4df25a4ff03fb261ea124c0"
  "The reviewed commit of the verdict tests.")

(describe "reviewnator-github-verdict-request"
  (it "submits the pending review with the verdict's event and no body"
    (dolist (case '((approve "APPROVE") (request-changes "REQUEST_CHANGES")
                    (comment "COMMENT")))
      (expect (reviewnator-github-verdict-request "owner" "repo" 7 reviewnator-github-test--reviewed
                                                (car case) "3591234567")
              :to-equal `(:method "POST"
                                  :path "/repos/owner/repo/pulls/7/reviews/3591234567/events"
                                  :body ((event . ,(cadr case)))))))

  (it "creates a review at the reviewed commit when none is pending"
    (dolist (case '((approve "APPROVE") (request-changes "REQUEST_CHANGES")
                    (comment "COMMENT")))
      (expect (reviewnator-github-verdict-request "owner" "repo" 7 reviewnator-github-test--reviewed
                                                (car case) nil)
              :to-equal `(:method "POST" :path "/repos/owner/repo/pulls/7/reviews"
                                  :body ((commit_id . ,reviewnator-github-test--reviewed)
                                         (event . ,(cadr case))))))
    (expect (reviewnator-github-verdict-request "owner" "repo" 7 nil 'approve nil)
            :to-equal '(:method "POST" :path "/repos/owner/repo/pulls/7/reviews"
                                :body ((event . "APPROVE")))))

  (it "closes the pull request, whether a review is pending or not"
    (dolist (review '("3591234567" nil))
      (expect (reviewnator-github-verdict-request "owner" "repo" 7 reviewnator-github-test--reviewed
                                                'close review)
              :to-equal '(:method "PATCH" :path "/repos/owner/repo/pulls/7"
                                  :body ((state . "closed")))))))

(describe "Giving a verdict on GitHub"
  (it "submits the pending review with the verdict's event, which publishes its drafts"
    (dolist (case '((approve "APPROVE") (request-changes "REQUEST_CHANGES")
                    (comment "COMMENT")))
      (reviewnator-github-test--answer
       "reviews" (reviewnator-github-test--pending "General." 3)
       "/repos/owner/repo/pulls/7/reviews/3591234567/events" '((state . "COMMENTED")))
      (reviewnator-host-verdict 'github "owner" "repo" 7 reviewnator-github-test--reviewed
                              (car case))
      (expect (reviewnator-github-test--calls)
              :to-equal `(("reviews" "POST" ((owner . "owner") (repo . "repo") (number . 7)))
                          ("/repos/owner/repo/pulls/7/reviews/3591234567/events" "POST"
                           ((event . ,(cadr case))))))))

  (it "makes a review at the reviewed commit when none is pending"
    (dolist (case '((approve "APPROVE") (request-changes "REQUEST_CHANGES")))
      (reviewnator-github-test--answer
       "reviews" (reviewnator-github-test--pending)
       "/repos/owner/repo/pulls/7/reviews" '((state . "APPROVED")))
      (reviewnator-host-verdict 'github "owner" "repo" 7 reviewnator-github-test--reviewed
                              (car case))
      (expect (cadr (reviewnator-github-test--calls))
              :to-equal `("/repos/owner/repo/pulls/7/reviews" "POST"
                          ((commit_id . ,reviewnator-github-test--reviewed)
                           (event . ,(cadr case)))))))

  (it "closes the pull request and leaves the drafts pending"
    (reviewnator-github-test--answer "/repos/owner/repo/pulls/7" '((state . "closed")))
    (reviewnator-host-verdict 'github "owner" "repo" 7 reviewnator-github-test--reviewed 'close)
    (expect (reviewnator-github-test--calls)
            :to-equal '(("/repos/owner/repo/pulls/7" "PATCH" ((state . "closed"))))))

  (it "lets GitHub's refusal reach the user, as on the reviewer's own pull request"
    (spy-on 'reviewnator-github--api
            :and-call-fake
            (lambda (path &rest _)
              (if (equal path "graphql")
                  (reviewnator-github-test--pending "" 1)
                (signal 'reviewnator-github-error
                        (list :kind 'other :err (reviewnator-github-test--failure 'own-422)
                              :path path)))))
    (expect (reviewnator-host-verdict 'github "owner" "repo" 7 reviewnator-github-test--reviewed
                                    'approve)
            :to-throw 'reviewnator-github-error
            `(:kind other
                    :err ,(concat "gh: Unprocessable Entity (HTTP 422): Could not approve for "
                                  "pull request review. Can not approve your own pull request")
                    :path "/repos/owner/repo/pulls/7/reviews/3591234567/events"))))

;;;; Posting

(defconst reviewnator-github-test--commit "f98599902f02d596e4df25a4ff03fb261ea124c0"
  "The reviewed commit of the posting tests.")

(describe "reviewnator-github-comment-request"
  (it "places a published comment on one new line"
    (expect (reviewnator-github-comment-request
             reviewnator-github-test--commit '(:file "README.md" :side new :first 20 :last 20)
             "Hi.")
            :to-equal `((body . "Hi.") (commit_id . ,reviewnator-github-test--commit)
                        (path . "README.md") (line . 20) (side . "RIGHT"))))

  (it "places a published comment on a range of new lines"
    (expect (reviewnator-github-comment-request
             reviewnator-github-test--commit '(:file "README.md" :side new :first 21 :last 23)
             "Hi.")
            :to-equal `((body . "Hi.") (commit_id . ,reviewnator-github-test--commit)
                        (path . "README.md") (line . 23) (side . "RIGHT")
                        (start_line . 21) (start_side . "RIGHT"))))

  (it "places a published comment on old lines on the left side"
    (expect (reviewnator-github-comment-request
             reviewnator-github-test--commit '(:file "README.md" :side old :first 20 :last 20)
             "Hi.")
            :to-equal `((body . "Hi.") (commit_id . ,reviewnator-github-test--commit)
                        (path . "README.md") (line . 20) (side . "LEFT")))
    (expect (reviewnator-github-comment-request
             reviewnator-github-test--commit '(:file "README.md" :side old :first 18 :last 20)
             "Hi.")
            :to-equal `((body . "Hi.") (commit_id . ,reviewnator-github-test--commit)
                        (path . "README.md") (line . 20) (side . "LEFT")
                        (start_line . 18) (start_side . "LEFT"))))

  (it "places a published comment on a whole file"
    (expect (reviewnator-github-comment-request
             reviewnator-github-test--commit '(:file "README.md") "Hi.")
            :to-equal `((body . "Hi.") (commit_id . ,reviewnator-github-test--commit)
                        (path . "README.md") (subject_type . "file")))))

(describe "reviewnator-github-thread-input"
  (it "places a draft thread on one new line"
    (expect (reviewnator-github-thread-input
             "PRR_1" '(:file "README.md" :side new :first 20 :last 20) "Hi.")
            :to-equal '((pullRequestReviewId . "PRR_1") (body . "Hi.") (path . "README.md")
                        (line . 20) (side . "RIGHT"))))

  (it "places a draft thread on a range of new lines"
    (expect (reviewnator-github-thread-input
             "PRR_1" '(:file "README.md" :side new :first 21 :last 23) "Hi.")
            :to-equal '((pullRequestReviewId . "PRR_1") (body . "Hi.") (path . "README.md")
                        (line . 23) (side . "RIGHT") (startLine . 21) (startSide . "RIGHT"))))

  (it "places a draft thread on old lines on the left side"
    (expect (reviewnator-github-thread-input
             "PRR_1" '(:file "README.md" :side old :first 20 :last 20) "Hi.")
            :to-equal '((pullRequestReviewId . "PRR_1") (body . "Hi.") (path . "README.md")
                        (line . 20) (side . "LEFT")))
    (expect (reviewnator-github-thread-input
             "PRR_1" '(:file "README.md" :side old :first 18 :last 20) "Hi.")
            :to-equal '((pullRequestReviewId . "PRR_1") (body . "Hi.") (path . "README.md")
                        (line . 20) (side . "LEFT") (startLine . 18) (startSide . "LEFT"))))

  (it "places a draft thread on a whole file"
    (expect (reviewnator-github-thread-input "PRR_1" '(:file "README.md") "Hi.")
            :to-equal '((pullRequestReviewId . "PRR_1") (body . "Hi.") (path . "README.md")
                        (subjectType . "FILE")))))

(describe "reviewnator-github-review-body"
  (it "is the note's body when the old body is blank"
    (expect (reviewnator-github-review-body nil "General.") :to-equal "General.")
    (expect (reviewnator-github-review-body " \n" "General.") :to-equal "General."))

  (it "adds the note's body after a rule"
    (expect (reviewnator-github-review-body "First." "Second.")
            :to-equal "First.\n\n---\n\nSecond.")))

(defun reviewnator-github-test--pending (&optional body count)
  "Return GitHub's answer to the pending review query.
With COUNT, the reviewer has a pending review with BODY and COUNT
comments; without, none (facts.md, live check 2)."
  `((data (repository
           (pullRequest
            (id . "PR_kwDOQ1")
            (reviews (nodes ,@(when count
                                `(((id . "PRR_kwDOQ2") (fullDatabaseId . "3591234567")
                                   (body . ,(or body ""))
                                   (comments (totalCount . ,count))))))))))))

(defconst reviewnator-github-test--created
  '((data (addPullRequestReview
           (pullRequestReview (id . "PRR_kwDOnew") (fullDatabaseId . "3591230000")
                              (body . "")))))
  "GitHub's answer to `addPullRequestReview'.")

(defconst reviewnator-github-test--thread
  `((data (addPullRequestReviewThread
           (thread (comments (nodes ((fullDatabaseId . "4974647936")
                                     (url . ,(concat "https://github.com/owner/repo/pull/7"
                                                     "#discussion_r4974647936")))))))))
  "GitHub's answer to `addPullRequestReviewThread' (facts.md, live check 2).")

(defconst reviewnator-github-test--null-thread
  '((data (addPullRequestReviewThread (thread))))
  "GitHub's answer to a thread outside the diff (facts.md, live check 2).")

(defconst reviewnator-github-test--updated
  '((data (updatePullRequestReview (pullRequestReview (id . "PRR_kwDOQ2")))))
  "GitHub's answer to `updatePullRequestReview'.")

(defun reviewnator-github-test--key (path body)
  "Return the key of a call to PATH with BODY in the answers of the fake.
A GraphQL call's key is the first of `addPullRequestReviewThread',
`addPullRequestReview', `updatePullRequestReview' and `reviews' in its
query; a REST call's key is its path."
  (if (equal path "graphql")
      (let ((query (alist-get 'query (json-parse-string body :object-type 'alist)))
            (case-fold-search nil))
        (and (string-match (rx (or "addPullRequestReviewThread" "addPullRequestReview"
                                   "updatePullRequestReview" "reviews"))
                           query)
             (match-string 0 query)))
    path))

(defun reviewnator-github-test--answer (&rest answers)
  "Make `reviewnator-github--api' answer each call with its JSON in ANSWERS.
ANSWERS is a plist from a key (see `reviewnator-github-test--key') to
the JSON."
  (spy-on 'reviewnator-github--api
          :and-call-fake
          (lambda (path &optional _callback _method body)
            (let ((key (reviewnator-github-test--key path body)))
              (or (plist-get answers key #'equal)
                  (error "Unexpected call %s" key))))))

(defun reviewnator-github-test--calls ()
  "Return the calls to `reviewnator-github--api' as (KEY METHOD BODY).
BODY is parsed; for a GraphQL call it is its variables."
  (mapcar (lambda (args)
            (pcase-let ((`(,path ,_callback ,method ,body) args))
              (let ((json (and body (json-parse-string body :object-type 'alist))))
                (list (reviewnator-github-test--key path body) method
                      (if (equal path "graphql") (alist-get 'variables json) json)))))
          (spy-calls-all-args 'reviewnator-github--api)))

(describe "Posting a draft on GitHub"
  (it "adds a thread to the pending review that exists"
    (reviewnator-github-test--answer "reviews" (reviewnator-github-test--pending "" 2)
                                   "addPullRequestReviewThread" reviewnator-github-test--thread)
    (expect (reviewnator-host-post-comment
             'github "owner" "repo" 7 reviewnator-github-test--commit
             '(:file "README.md" :side new :first 21 :last 23) "Hi." t)
            :to-equal '(:id "4974647936"
                            :link "https://github.com/owner/repo/pull/7#discussion_r4974647936"
                            :pending t))
    (expect (reviewnator-github-test--calls)
            :to-equal '(("reviews" "POST" ((owner . "owner") (repo . "repo") (number . 7)))
                        ("addPullRequestReviewThread" "POST"
                         ((input (pullRequestReviewId . "PRR_kwDOQ2") (body . "Hi.")
                                 (path . "README.md") (line . 23) (side . "RIGHT")
                                 (startLine . 21) (startSide . "RIGHT")))))))

  (it "starts a pending review at the reviewed commit when there is none"
    (reviewnator-github-test--answer "reviews" (reviewnator-github-test--pending)
                                   "addPullRequestReview" reviewnator-github-test--created
                                   "addPullRequestReviewThread" reviewnator-github-test--thread)
    (expect (plist-get (reviewnator-host-post-comment
                        'github "owner" "repo" 7 reviewnator-github-test--commit
                        '(:file "README.md") "Hi." t)
                       :id)
            :to-equal "4974647936")
    (expect (reviewnator-github-test--calls)
            :to-equal `(("reviews" "POST" ((owner . "owner") (repo . "repo") (number . 7)))
                        ("addPullRequestReview" "POST"
                         ((pullRequestId . "PR_kwDOQ1")
                          (commitOID . ,reviewnator-github-test--commit)))
                        ("addPullRequestReviewThread" "POST"
                         ((input (pullRequestReviewId . "PRR_kwDOnew") (body . "Hi.")
                                 (path . "README.md") (subjectType . "FILE")))))))

  (it "signals an error when GitHub adds no thread, for lines outside the diff"
    (reviewnator-github-test--answer "reviews" (reviewnator-github-test--pending "" 0)
                                   "addPullRequestReviewThread"
                                   reviewnator-github-test--null-thread)
    (expect (reviewnator-host-post-comment
             'github "owner" "repo" 7 reviewnator-github-test--commit
             '(:file "README.md" :side new :first 5 :last 5) "Hi." t)
            :to-throw 'reviewnator-github-error
            `(:kind other
                    :err ,(concat "GitHub did not add the comment on README.md:"
                                  " the lines are not part of the diff")
                    :path "graphql")))

  (it "puts a note with no place into the blank body of the pending review"
    (reviewnator-github-test--answer "reviews" (reviewnator-github-test--pending "" 2)
                                   "updatePullRequestReview" reviewnator-github-test--updated)
    (expect (reviewnator-host-post-comment
             'github "owner" "repo" 7 reviewnator-github-test--commit nil "General." t)
            :to-equal '(:id "3591234567" :link "https://github.com/owner/repo/pull/7"
                            :pending t))
    (expect (cadr (reviewnator-github-test--calls))
            :to-equal '("updatePullRequestReview" "POST"
                        ((id . "PRR_kwDOQ2") (body . "General.")))))

  (it "adds a note with no place after the body the pending review has"
    (reviewnator-github-test--answer "reviews" (reviewnator-github-test--pending "First." 0)
                                   "updatePullRequestReview" reviewnator-github-test--updated)
    (reviewnator-host-post-comment
     'github "owner" "repo" 7 reviewnator-github-test--commit nil "General." t)
    (expect (cadr (reviewnator-github-test--calls))
            :to-equal '("updatePullRequestReview" "POST"
                        ((id . "PRR_kwDOQ2") (body . "First.\n\n---\n\nGeneral."))))))

(describe "Posting a published comment on GitHub"
  (it "posts a note on a file as a pull request comment at the reviewed commit"
    (reviewnator-github-test--answer
     "/repos/owner/repo/pulls/7/comments"
     '((id . 2591234567)
       (html_url . "https://github.com/owner/repo/pull/7#discussion_r2591234567")))
    (expect (reviewnator-host-post-comment
             'github "owner" "repo" 7 reviewnator-github-test--commit
             '(:file "README.md" :side old :first 20 :last 20) "Hi." nil)
            :to-equal '(:id 2591234567
                            :link "https://github.com/owner/repo/pull/7#discussion_r2591234567"
                            :pending nil))
    (expect (reviewnator-github-test--calls)
            :to-equal `(("/repos/owner/repo/pulls/7/comments" "POST"
                         ((body . "Hi.") (commit_id . ,reviewnator-github-test--commit)
                          (path . "README.md") (line . 20) (side . "LEFT"))))))

  (it "posts a note with no place as a comment on the conversation"
    (reviewnator-github-test--answer
     "/repos/owner/repo/issues/7/comments"
     '((id . 3712345678)
       (html_url . "https://github.com/owner/repo/pull/7#issuecomment-3712345678")))
    (expect (reviewnator-host-post-comment
             'github "owner" "repo" 7 reviewnator-github-test--commit nil "General." nil)
            :to-equal '(:id 3712345678
                            :link "https://github.com/owner/repo/pull/7#issuecomment-3712345678"
                            :pending nil))
    (expect (reviewnator-github-test--calls)
            :to-equal '(("/repos/owner/repo/issues/7/comments" "POST"
                         ((body . "General."))))))

  (it "lets GitHub's refusal of a line reach the user"
    (spy-on 'reviewnator-github--api
            :and-call-fake
            (lambda (path &rest _)
              (signal 'reviewnator-github-error
                      (list :kind 'other :err (reviewnator-github-test--failure 'line-422)
                            :path path))))
    (expect (reviewnator-host-post-comment
             'github "owner" "repo" 7 reviewnator-github-test--commit
             '(:file "README.md" :side new :first 5 :last 5) "Hi." nil)
            :to-throw 'reviewnator-github-error
            `(:kind other
                    :err ,(concat "gh: Validation Failed (HTTP 422): "
                                  "pull_request_review_thread.line: could not be resolved")
                    :path "/repos/owner/repo/pulls/7/comments"))))

(describe "The waiting drafts on GitHub"
  (it "are none when the reviewer has no pending review"
    (reviewnator-github-test--answer "reviews" (reviewnator-github-test--pending))
    (expect (reviewnator-host-waiting-drafts 'github "owner" "repo" 7) :to-equal 0))

  (it "are the comments of the pending review"
    (reviewnator-github-test--answer "reviews" (reviewnator-github-test--pending " \n" 3))
    (expect (reviewnator-host-waiting-drafts 'github "owner" "repo" 7) :to-equal 3))

  (it "count a body that is not blank as one more"
    (reviewnator-github-test--answer "reviews" (reviewnator-github-test--pending "General." 3))
    (expect (reviewnator-host-waiting-drafts 'github "owner" "repo" 7) :to-equal 4))

  (it "count a body alone as one"
    (reviewnator-github-test--answer "reviews" (reviewnator-github-test--pending "General." 0))
    (expect (reviewnator-host-waiting-drafts 'github "owner" "repo" 7) :to-equal 1)))

(describe "reviewnator-github--api"
  :var (dir)
  (before-each
    (setq dir (make-temp-file "reviewnator-gh-" t))
    (let ((script (expand-file-name "gh" dir)))
      (with-temp-file script
        (insert "#!/bin/sh\n"
                "[ \"$1\" = api ] || exit 2\n"
                "if [ \"$2\" = /missing ]; then\n"
                "  echo 'gh: Not Found (HTTP 404)' >&2\n"
                "  printf '{\"message\":\"Not Found\",\"status\":\"404\"}'; exit 1\n"
                "fi\n"
                "if [ \"$2\" = /pending ]; then\n"
                "  echo 'gh: Validation Failed (HTTP 422)' >&2\n"
                "  printf '{\"message\":\"Validation Failed\",\"errors\":[{\"field\":"
                "\"user_id\",\"message\":\"one pending review\"}]}'; exit 1\n"
                "fi\n"
                "if [ \"$2\" = /slow ]; then sleep 5; fi\n"
                "if [ \"$3\" = --method ] && [ \"$5\" = --input ] && [ \"$6\" = - ]; then\n"
                "  printf '{\"path\":\"%s\",\"method\":\"%s\",\"input\":' \"$2\" \"$4\"\n"
                "  cat; printf '}'; exit 0\n"
                "fi\n"
                "printf '{\"path\":\"%s\",\"args\":%s,\"none\":null,\"list\":[1,2]}' "
                "\"$2\" \"$#\"\n"))
      (set-file-modes script #o755)
      (setq reviewnator-github-program script)))
  (after-each
    (setq reviewnator-github-program "gh")
    (delete-directory dir t))

  (it "returns the parsed JSON of a GET, and logs the call"
    (expect (reviewnator-github--api "/repos/owner/repo/pulls/7")
            :to-equal '((path . "/repos/owner/repo/pulls/7") (args . 2) (none) (list 1 2)))
    (expect (with-current-buffer "*reviewnator-log*" (buffer-string))
            :to-match "api /repos/owner/repo/pulls/7"))

  (it "sends a method and a JSON body on standard input"
    (expect (reviewnator-github--api "/repos/owner/repo/pulls/7/comments" nil
                                   "POST" "{\"body\":\"Hi\"}")
            :to-equal '((path . "/repos/owner/repo/pulls/7/comments")
                        (method . "POST") (input (body . "Hi"))))
    (expect (with-current-buffer "*reviewnator-log*" (buffer-string))
            :to-match "api /repos/owner/repo/pulls/7/comments --method POST --input -"))

  (it "sends a GraphQL query and its variables in the body"
    (expect (reviewnator-github--graphql "query($n: Int!) { x(n: $n) }" '((n . 7)))
            :to-equal '((path . "graphql") (method . "POST")
                        (input (query . "query($n: Int!) { x(n: $n) }")
                               (variables (n . 7))))))

  (it "signals the error kind and the joined error text on failure"
    (expect (reviewnator-github--api "/missing")
            :to-throw 'reviewnator-github-error
            '(:kind not-found :err "gh: Not Found (HTTP 404)" :path "/missing"))
    (expect (reviewnator-github--api "/pending")
            :to-throw 'reviewnator-github-error
            '(:kind other :err "gh: Validation Failed (HTTP 422): user_id: one pending review"
                    :path "/pending"))
    (expect (with-current-buffer "*reviewnator-log*" (buffer-string))
            :to-match "gh: Not Found (HTTP 404)"))

  (it "signals an error of the code host seam"
    (expect (get 'reviewnator-github-error 'error-conditions)
            :to-contain 'reviewnator-host-error))

  (it "stops a call that runs longer than the timeout"
    (let ((reviewnator-github-timeout 0.3))
      (expect (reviewnator-github--api "/slow")
              :to-throw 'reviewnator-github-error
              '(:kind timeout :err "gh timed out after 0.3 s" :path "/slow"))))

  ;; Regression: while another process keeps sending output, as an ECA
  ;; chat or a language server does, Emacs may never run the sentinel of
  ;; the finished `gh' process; the call froze Emacs until C-g.
  (it "returns while another process keeps sending output"
    (let ((noise (make-process :name "reviewnator-test-noise" :connection-type 'pipe
                               :noquery t :command '("yes" "noise")
                               :filter #'ignore)))
      (unwind-protect
          (expect (with-timeout (5 'hung)
                    (alist-get 'path (reviewnator-github--api "/user")))
                  :to-equal "/user")
        (delete-process noise))))

  (it "stops a call that runs longer than the timeout while another process sends output"
    (let ((reviewnator-github-timeout 0.3)
          (noise (make-process :name "reviewnator-test-noise" :connection-type 'pipe
                               :noquery t :command '("yes" "noise")
                               :filter #'ignore)))
      (unwind-protect
          (expect (with-timeout (5 'hung) (reviewnator-github--api "/slow"))
                  :to-throw 'reviewnator-github-error
                  '(:kind timeout :err "gh timed out after 0.3 s" :path "/slow"))
        (delete-process noise))))

  (it "calls the callback with the result or the error when run asynchronously"
    (let (calls)
      (reviewnator-github--api "/ok" (lambda (result error) (push (list result error) calls)))
      (reviewnator-github--api "/missing" (lambda (result error) (push (list result error) calls)))
      (with-timeout (10 (error "No callback"))
        (while (< (length calls) 2) (accept-process-output nil 0.05)))
      (expect (seq-find #'car calls)
              :to-equal '(((path . "/ok") (args . 2) (none) (list 1 2)) nil))
      (expect (seq-find (lambda (call) (not (car call))) calls)
              :to-equal '(nil (:kind not-found :err "gh: Not Found (HTTP 404)"
                                     :path "/missing"))))))

(provide 'reviewnator-github-test)
;;; reviewnator-github-test.el ends here
