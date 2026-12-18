;;; reviewnator-background-test.el --- Tests of the background check -*- lexical-binding: t; -*-

;;; Commentary:

;; The background check that runs when a review status buffer is created:
;; the pure choice of its message, the asynchronous call through a spy on
;; `reviewnator-bitbucket--api', and the first status buffer of an Emacs
;; session, in a child Emacs that loads reviewnator the way the config does.

;;; Code:

(require 'buttercup)
(require 'reviewnator)
(require 'reviewnator-fixture
         (expand-file-name "reviewnator-fixture"
                           (file-name-directory (or load-file-name buffer-file-name))))
(require 'reviewnator-status-fixture
         (expand-file-name "reviewnator-status-fixture"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defconst reviewnator-background-test--reviewed "a1b2c3d4e5f60718293a4b5c6d7e8f9012345678"
  "A reviewed commit.")

(defun reviewnator-background-test--object (state hash &optional closed-by)
  "Return the facts of a pull request in STATE with source HASH.
CLOSED-BY is the display name of who merged or declined it."
  (list :state state :source-hash hash :closed-by closed-by))

(describe "reviewnator-background-check-text"
  (it "says nothing for an open pull request at the reviewed commit"
    (expect (reviewnator-background-check-text
             14593 reviewnator-background-test--reviewed
             (reviewnator-background-test--object 'open "a1b2c3d4e5f6") nil)
            :to-be nil))

  (it "says that an open pull request has new commits"
    (expect (reviewnator-background-check-text
             14593 reviewnator-background-test--reviewed
             (reviewnator-background-test--object 'open "ffffffffffff") nil)
            :to-equal "#14593 has new commits. Type R to refresh."))

  (it "says who merged a pull request with a newer source commit, and what to type"
    (expect (reviewnator-background-check-text
             14593 reviewnator-background-test--reviewed
             (reviewnator-background-test--object 'merged "ffffffffffff" "Ann Lee") nil)
            :to-equal
            "#14593 was merged by Ann Lee. Type R for its final version, C-c r f to finish."))

  (it "says who declined a pull request with a newer source commit, and what to type"
    (expect (reviewnator-background-check-text
             14593 reviewnator-background-test--reviewed
             (reviewnator-background-test--object 'closed "ffffffffffff" "Ann Lee") nil)
            :to-equal
            "#14593 was declined by Ann Lee. Type R for its final version, C-c r f to finish."))

  (it "says only who merged a pull request with nothing new"
    (expect (reviewnator-background-check-text
             14593 reviewnator-background-test--reviewed
             (reviewnator-background-test--object 'merged "a1b2c3d4e5f6" "Ann Lee") nil)
            :to-equal "#14593 was merged by Ann Lee."))

  (it "says only who declined a pull request with nothing new"
    (expect (reviewnator-background-check-text
             14593 reviewnator-background-test--reviewed
             (reviewnator-background-test--object 'closed "a1b2c3d4e5f6" "Ann Lee") nil)
            :to-equal "#14593 was declined by Ann Lee."))

  (it "names the state with the word of the review's host"
    (cl-defmethod reviewnator-host-state-name ((_host (eql background-test)) _state) "shut")
    (expect (reviewnator-background-check-text
             14593 reviewnator-background-test--reviewed
             (reviewnator-background-test--object 'closed "a1b2c3d4e5f6" "Ann Lee") nil
             'background-test)
            :to-equal "#14593 was shut by Ann Lee."))

  (it "says that Bitbucket could not be reached when the request failed"
    (expect (reviewnator-background-check-text
             14593 reviewnator-background-test--reviewed
             nil '(:kind timeout :err "bkt timed out after 15 s\n" :path "/x"))
            :to-equal "#14593: could not reach Bitbucket")))

(describe "The background check of a review status buffer"
  :var (fixture worktree)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (reviewnator-fixture-create))
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-status-fixture-open fixture))
      (reviewnator-fixture-agent-push fixture 'commit-on-top))
    (spy-on 'reviewnator-bitbucket--api
            :and-call-fake (lambda (_path &optional callback)
                             (funcall callback (reviewnator-fixture-pull-request fixture) nil)))
    (spy-on 'message))
  (after-each
    (reviewnator-status-fixture-kill-buffers)
    (when fixture (reviewnator-fixture-delete fixture)))

  (it "asks Bitbucket once, asynchronously, when the buffer is created, and not on g"
    (reviewnator-fixture-with-environment
      (let ((reviewnator-background-check t))
        (reviewnator-status-fixture-show worktree)
        (expect (spy-calls-count 'reviewnator-bitbucket--api) :to-equal 1)
        (expect (spy-calls-args-for 'reviewnator-bitbucket--api 0)
                :to-equal (list "/repositories/fixture/repo/pullrequests/1"
                                (cadr (spy-calls-args-for 'reviewnator-bitbucket--api 0))))
        (expect (functionp (cadr (spy-calls-args-for 'reviewnator-bitbucket--api 0)))
                :to-be-truthy)
        (expect 'message :to-have-been-called-with
                "%s" "#1 has new commits. Type R to refresh.")
        (reviewnator-status-fixture-press "g")
        (expect (spy-calls-count 'reviewnator-bitbucket--api) :to-equal 1))))

  (it "does not ask again when the status buffer that exists is shown again"
    (reviewnator-fixture-with-environment
      (let ((reviewnator-background-check t))
        (reviewnator-status-fixture-show worktree)
        (reviewnator-status-fixture-show worktree)
        (expect (spy-calls-count 'reviewnator-bitbucket--api) :to-equal 1))))

  (it "is not run for the status buffer of a repository that is not a review"
    (reviewnator-fixture-with-environment
      (let ((reviewnator-background-check t))
        (reviewnator-status-fixture-show (plist-get fixture :clone))
        (expect 'reviewnator-bitbucket--api :not :to-have-been-called))))

  (it "reports a failed request in the echo area"
    (reviewnator-fixture-with-environment
      (spy-on 'reviewnator-bitbucket--api
              :and-call-fake (lambda (path &optional callback)
                               (funcall callback nil (list :kind 'other :err "boom\n"
                                                           :path path))))
      (let ((reviewnator-background-check t))
        (reviewnator-status-fixture-show worktree))
      (expect 'message :to-have-been-called-with
              "%s" "#1: could not reach Bitbucket")))

  (it "reports a request that cannot start, and the buffer still opens"
    (reviewnator-fixture-with-environment
      (spy-on 'reviewnator-bitbucket--api
              :and-call-fake (lambda (&rest _) (user-error "Cannot find `bkt' on `exec-path'")))
      (let ((reviewnator-background-check t))
        (expect (bufferp (reviewnator-status-fixture-show worktree)) :to-be-truthy))
      (expect 'message :to-have-been-called-with
              "%s" "#1: could not reach Bitbucket"))))

(defun reviewnator-background-test--child-emacs (worktree)
  "Show the status buffer of WORKTREE in a child Emacs that loads reviewnator on use.
The child loads reviewnator as `setup-reviewnator.el' does, from
`magit-status-mode-hook' when the first status buffer is set up, with
`reviewnator-bitbucket--api' replaced by a fake.  Return its output: one
line per call of the API and of the interrupted-refresh check."
  (let* ((program
          `(progn
             (setq load-path ',load-path)
             (autoload 'reviewnator-status-maybe-enable "reviewnator" nil t)
             (add-hook 'magit-status-mode-hook #'reviewnator-status-maybe-enable)
             (with-eval-after-load 'reviewnator
               (advice-add 'reviewnator-check-interrupted :before
                           (lambda (&rest _) (princ "interrupted-check\n")))
               (advice-add 'reviewnator-bitbucket--api :override
                           (lambda (path &optional callback)
                             (princ (format "api %s %s\n" path (functionp callback))))))
             (require 'magit)
             (magit-status-setup-buffer ,(file-name-as-directory worktree)))))
    (with-temp-buffer
      (let ((exit (call-process (expand-file-name invocation-name invocation-directory)
                                nil t nil "-Q" "--batch" "--eval" (prin1-to-string program))))
        (unless (eql exit 0)
          (error "Child Emacs failed: %s" (buffer-string)))
        (buffer-string)))))

(describe "The first review status buffer of an Emacs session"
  :var (fixture worktree)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (reviewnator-fixture-create))
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-status-fixture-open fixture))))
  (after-each
    (when fixture (reviewnator-fixture-delete fixture)))

  (it "gets the background check and the interrupted-refresh check"
    (reviewnator-fixture-with-environment
      (let ((output (reviewnator-background-test--child-emacs worktree)))
        (expect output :to-match "^interrupted-check$")
        (expect output :to-match "^api /repositories/fixture/repo/pullrequests/1 t$")))))

;;; reviewnator-background-test.el ends here
