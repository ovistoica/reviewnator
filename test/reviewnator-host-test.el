;;; reviewnator-host-test.el --- Tests of the code host seam -*- lexical-binding: t; -*-

;;; Commentary:

;; The host of a review, the host registry, and shared code driven through
;; the fake code host of `reviewnator-fake-host', with no `bkt'.

;;; Code:

(require 'buttercup)
(require 'reviewnator)
(require 'reviewnator-fake-host
         (expand-file-name "reviewnator-fake-host"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defvar projectile-known-projects)

(describe "reviewnator-host-of"
  (it "reads a state file without :host as a Bitbucket review"
    (let ((file (make-temp-file "reviewnator-state-" nil ".eld")))
      (unwind-protect
          (progn
            (reviewnator-git-write-state
             file '(:link "https://bitbucket.org/ws/repo/pull-requests/1"
                    :workspace "ws" :repo "repo" :id 1))
            (expect (reviewnator-host-of (reviewnator-git-read-state file))
                    :to-be 'bitbucket))
        (delete-file file))))

  (it "reads the :host of a state file"
    (expect (reviewnator-host-of '(:host fake :id 1)) :to-be 'fake)))

(describe "reviewnator-host-state-name"
  (it "gives each host's own word for a state"
    (expect (reviewnator-host-state-name 'fake 'closed) :to-equal "closed")
    (expect (reviewnator-host-state-name 'bitbucket 'closed) :to-equal "declined")))

(describe "reviewnator-host-read-link"
  (it "gives the link to the first host of reviewnator-hosts that parses it"
    (let ((reviewnator-hosts '(fake bitbucket)))
      (expect (reviewnator-host-read-link "fake:ws/repo/7")
              :to-equal '(:host fake :workspace "ws" :repo "repo" :id 7))
      (expect (reviewnator-host-read-link "https://bitbucket.org/ws/repo/pull-requests/7/diff")
              :to-equal '(:host bitbucket :workspace "ws" :repo "repo" :id 7))))

  (it "parses no link of a host that is not in reviewnator-hosts"
    (let ((reviewnator-hosts '(bitbucket)))
      (expect (reviewnator-host-read-link "fake:ws/repo/7") :to-be nil))))

(describe "reviewnator-host-find-link"
  (it "finds the first link of a host inside a text"
    (let ((reviewnator-hosts '(bitbucket fake)))
      (expect (reviewnator-host-find-link "see (fake:ws/repo/7) please")
              :to-equal "fake:ws/repo/7")
      (expect (reviewnator-host-find-link
               "[PR](https://bitbucket.org/ws/repo/pull-requests/2/diff) and fake:ws/repo/7")
              :to-equal "https://bitbucket.org/ws/repo/pull-requests/2/diff")
      (expect (reviewnator-host-find-link "see https://bitbucket.org/ws/repo/pull-requests/2, ok")
              :to-equal "https://bitbucket.org/ws/repo/pull-requests/2")
      (expect (reviewnator-host-find-link "no link here") :to-be nil))))

(describe "The open prompt on the fake host"
  :var (fixture clone)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (reviewnator-fixture-create)
          clone (file-name-as-directory (plist-get fixture :clone)))
    (reviewnator-fake-host-setup fixture)
    (spy-on 'reviewnator-magit-show)
    (spy-on 'reviewnator-bitbucket--api))
  (after-each
    (when fixture (reviewnator-fixture-delete fixture)))

  (it "parses a fake link from the kill ring and opens a review of the git fixture"
    (reviewnator-fixture-with-environment
      (let ((reviewnator-hosts '(fake))
            (reviewnator-clone-directories nil)
            (projectile-known-projects (list clone))
            (kill-ring (list (format "open %s please" (reviewnator-fake-host-link fixture))))
            (worktree (reviewnator-git-worktree-directory clone 1)))
        (spy-on 'completing-read
                :and-call-fake (lambda (_prompt _collection _predicate _require-match
                                                _initial _history default &rest _)
                                 default))
        (with-temp-buffer
          (call-interactively #'reviewnator-open))
        (expect 'reviewnator-magit-show :to-have-been-called-with worktree)
        (let ((state (reviewnator-git-read-state (reviewnator-git-state-file worktree))))
          (expect (plist-get state :host) :to-be 'fake)
          (expect (plist-get state :link) :to-equal "fake:fixture/repo/1")
          (expect (plist-get state :title) :to-equal "The fixture pull request"))
        (expect (reviewnator-fixture-git worktree "diff" "--name-only")
                :to-match "new-unreviewed.txt")
        (expect 'reviewnator-bitbucket--api :not :to-have-been-called))))

  (it "turns a failed request of the host into its error text"
    (reviewnator-fixture-with-environment
      (setq reviewnator-fake-host (plist-put reviewnator-fake-host :fail '(pull-request)))
      (let ((reviewnator-hosts '(fake))
            (reviewnator-clone-directories nil)
            (projectile-known-projects (list clone)))
        (expect (reviewnator-open (reviewnator-fake-host-link fixture))
                :to-throw 'user-error
                '("#1: Fake request failed on the fake host: fake pull-request failed")))))

  (it "finds a clone whose upstream, not origin, names the repository, and fetches from it"
    (reviewnator-fixture-with-environment
      ;; The reviewer's clone: origin is the reviewer's fork, which lacks the
      ;; pull request; upstream is the repository of the pull request.
      (let ((fork (expand-file-name "fork.git" (plist-get fixture :root))))
        (reviewnator-fixture-git (plist-get fixture :root) "init" "-q" "--bare" fork)
        (reviewnator-fixture-git clone "remote" "rename" "origin" "upstream")
        (reviewnator-fixture-git clone "remote" "add" "origin" fork))
      (spy-on 'message)
      (let ((reviewnator-hosts '(fake))
            (reviewnator-clone-directories nil)
            (projectile-known-projects (list clone))
            (worktree (reviewnator-git-worktree-directory clone 1))
            (agent (plist-get fixture :agent)))
        (reviewnator-open (reviewnator-fake-host-link fixture))
        (expect (plist-get (reviewnator-git-read-state (reviewnator-git-state-file worktree))
                           :remote)
                :to-equal "upstream")
        (expect (reviewnator-fixture-git clone "rev-parse" "refs/reviewnator/1/tip")
                :to-equal (reviewnator-fixture-git agent "rev-parse" reviewnator-fixture-source))
        (reviewnator-fixture-agent-push fixture 'commit-on-top)
        (let ((default-directory worktree))
          (reviewnator-refresh))
        (expect (reviewnator-fixture-git clone "rev-parse" "refs/reviewnator/1/tip")
                :to-equal (reviewnator-fixture-git agent "rev-parse" reviewnator-fixture-source))
        (expect (reviewnator-fixture-git worktree "diff" "--name-only")
                :to-match "added-later.txt")))))

(describe "reviewnator-chat-match-p through the review's host"
  (it "compares fake links by their canonical part"
    (let ((reviewnator-hosts '(bitbucket fake)))
      (expect (reviewnator-chat-match-p '(:title "CHM-1 chat" :text "see fake:ws/repo/7")
                                      "CHM-1" "fake:ws/repo/7" 'fake)
              :to-be-truthy)
      (expect (reviewnator-chat-match-p '(:title "CHM-1 chat" :text "see fake:ws/repo/71")
                                      "CHM-1" "fake:ws/repo/7" 'fake)
              :not :to-be-truthy))))

(provide 'reviewnator-host-test)
;;; reviewnator-host-test.el ends here
