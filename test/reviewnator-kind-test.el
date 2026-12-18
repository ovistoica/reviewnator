;;; reviewnator-kind-test.el --- Tests of the kind of a review -*- lexical-binding: t; -*-

;;; Commentary:

;; Every review is an agent review or a peer review.  The kind is read
;; from `reviewnator.eld', detected at open through the fake code host of
;; `reviewnator-fake-host', shown in the header and toggled with `C-c r t'.

;;; Code:

(require 'buttercup)
(require 'reviewnator)
(require 'map)
(require 'reviewnator-fake-host
         (expand-file-name "reviewnator-fake-host"
                           (file-name-directory (or load-file-name buffer-file-name))))
(require 'reviewnator-status-fixture
         (expand-file-name "reviewnator-status-fixture"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defvar projectile-known-projects)

(describe "reviewnator-git-kind"
  (it "reads a state file without :kind as an agent review"
    (let ((file (make-temp-file "reviewnator-state-" nil ".eld")))
      (unwind-protect
          (progn
            (reviewnator-git-write-state
             file '(:link "https://bitbucket.org/ws/repo/pull-requests/1"
                    :workspace "ws" :repo "repo" :id 1))
            (expect (reviewnator-git-kind (reviewnator-git-read-state file)) :to-be 'agent))
        (delete-file file))))

  (it "reads the :kind of a state file"
    (expect (reviewnator-git-kind '(:id 1 :kind peer)) :to-be 'peer)
    (expect (reviewnator-git-kind '(:id 1 :kind agent)) :to-be 'agent)))

(describe "The Kind line of the header"
  :var (facts)
  (before-each
    (setq facts (list :id 7 :title "T" :author "Ana" :source "s" :destination "main"
                      :tip "a1b2c3d" :subject "S" :link "fake:ws/repo/7"
                      :progress "0 of 1 files reviewed" :state 'open)))

  (it "comes after Author and reads Agent review for a review without :kind"
    (expect (seq-take (reviewnator-magit-header-lines facts) 3)
            :to-equal '("Review:    #7 T" "Author:    Ana" "Kind:      Agent review")))

  (it "reads Peer review for a peer review"
    (expect (nth 2 (reviewnator-magit-header-lines (plist-put facts :kind 'peer)))
            :to-equal "Kind:      Peer review")))

(defun reviewnator-kind-test--open (fixture flip &rest fields)
  "Open FIXTURE's review on the fake host and return its kind.
FIELDS go to `reviewnator-fake-host-setup'.  FLIP is the prefix argument
of `reviewnator-open'."
  (let ((clone (file-name-as-directory (plist-get fixture :clone))))
    (apply #'reviewnator-fake-host-setup fixture fields)
    (let ((reviewnator-hosts '(fake))
          (reviewnator-clone-directories nil)
          (projectile-known-projects (list clone)))
      (reviewnator-open (reviewnator-fake-host-link fixture) flip))
    (reviewnator-git-kind (reviewnator-git-read-state
                         (reviewnator-git-state-file
                          (reviewnator-git-worktree-directory clone 1))))))

(describe "The kind at open, on the fake host"
  :var (fixture messages)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (reviewnator-fixture-create)
          messages nil)
    (spy-on 'reviewnator-magit-show)
    (spy-on 'message :and-call-fake
            (lambda (format &rest args)
              (when format (push (apply #'format-message format args) messages)))))
  (after-each
    (when fixture (reviewnator-fixture-delete fixture)))

  (it "is agent when the author is the current user"
    (reviewnator-fixture-with-environment
      (expect (reviewnator-kind-test--open fixture nil :user "{agent}") :to-be 'agent)
      (expect (string-join messages "\n") :not :to-match "C-c r t")))

  (it "is peer when someone else wrote the pull request"
    (reviewnator-fixture-with-environment
      (expect (reviewnator-kind-test--open fixture nil :user "{reviewer}") :to-be 'peer)
      (expect (string-join messages "\n") :not :to-match "C-c r t")))

  (it "is agent with a hint when the current user cannot be read"
    (reviewnator-fixture-with-environment
      (expect (reviewnator-kind-test--open fixture nil :fail '(current-user)) :to-be 'agent)
      (expect (seq-find (lambda (text) (string-match-p "review opened in" text)) messages)
              :to-match "\\. Type C-c r t if this is a peer review\\'")))

  (it "is agent with a hint when the current user is unknown"
    (reviewnator-fixture-with-environment
      (dolist (user '(nil ""))
        (reviewnator-fixture-delete fixture)
        (setq fixture (reviewnator-fixture-create)
              messages nil)
        (expect (reviewnator-kind-test--open fixture nil :user user) :to-be 'agent)
        (expect (string-join messages "\n")
                :to-match "\\. Type C-c r t if this is a peer review"))))

  (it "is agent with a hint when the author is unknown"
    (reviewnator-fixture-with-environment
      (dolist (author '(nil ""))
        (reviewnator-fixture-delete fixture)
        (setq fixture (reviewnator-fixture-create)
              messages nil)
        (let ((facts (plist-get (reviewnator-fake-host-setup fixture) :facts)))
          (expect (reviewnator-kind-test--open fixture nil :user "{reviewer}"
                                             :facts (plist-put (copy-sequence facts)
                                                               :author-id author))
                  :to-be 'agent))
        (expect (string-join messages "\n")
                :to-match "\\. Type C-c r t if this is a peer review"))))

  (it "is peer with C-u when the author is the current user"
    (reviewnator-fixture-with-environment
      (expect (reviewnator-kind-test--open fixture '(4) :user "{agent}") :to-be 'peer)))

  (it "is agent with C-u when someone else wrote the pull request"
    (reviewnator-fixture-with-environment
      (expect (reviewnator-kind-test--open fixture '(4) :user "{reviewer}") :to-be 'agent)))

  (it "is peer with C-u when the current user cannot be read, with no hint"
    (reviewnator-fixture-with-environment
      (expect (reviewnator-kind-test--open fixture '(4) :fail '(current-user)) :to-be 'peer)
      (expect (string-join messages "\n") :not :to-match "C-c r t")))

  (it "does nothing extra with C-u on a review that exists"
    (reviewnator-fixture-with-environment
      (expect (reviewnator-kind-test--open fixture nil :user "{reviewer}") :to-be 'peer)
      (expect (reviewnator-kind-test--open fixture '(4) :user "{reviewer}") :to-be 'peer)))

  (it "asks the kind of the reviewer's own pull request from a fork, Agent review first"
    (reviewnator-fixture-with-environment
      (let ((facts (plist-get (reviewnator-fake-host-setup fixture) :facts))
            asked)
        (spy-on 'completing-read :and-call-fake
                (lambda (prompt collection &optional _pred _require _initial _hist default)
                  (push (list prompt (all-completions "" collection) default) asked)
                  default))
        (expect (reviewnator-kind-test--open fixture nil :user "{agent}"
                                           :facts (plist-put (copy-sequence facts)
                                                             :from-fork t))
                :to-be 'agent)
        (expect asked :to-equal '(("Kind of review #1: " ("Agent review" "Peer review")
                                   "Agent review"))))))

  (it "opens the reviewer's own pull request from a fork as a peer review when asked"
    (reviewnator-fixture-with-environment
      (let ((facts (plist-get (reviewnator-fake-host-setup fixture) :facts)))
        (spy-on 'completing-read :and-return-value "Peer review")
        (expect (reviewnator-kind-test--open fixture nil :user "{agent}"
                                           :facts (plist-put (copy-sequence facts)
                                                             :from-fork t))
                :to-be 'peer))))

  (it "opens the reviewer's own pull request from a fork as a peer review with C-u, unasked"
    (reviewnator-fixture-with-environment
      (let ((facts (plist-get (reviewnator-fake-host-setup fixture) :facts)))
        (spy-on 'completing-read)
        (expect (reviewnator-kind-test--open fixture '(4) :user "{agent}"
                                           :facts (plist-put (copy-sequence facts)
                                                             :from-fork t))
                :to-be 'peer)
        (expect 'completing-read :not :to-have-been-called))))

  (it "does not ask for the reviewer's own pull request from the same repository"
    (reviewnator-fixture-with-environment
      (spy-on 'completing-read)
      (expect (reviewnator-kind-test--open fixture nil :user "{agent}") :to-be 'agent)
      (expect 'completing-read :not :to-have-been-called)))

  (it "does not ask for someone else's pull request from a fork"
    (reviewnator-fixture-with-environment
      (let ((facts (plist-get (reviewnator-fake-host-setup fixture) :facts)))
        (spy-on 'completing-read)
        (expect (reviewnator-kind-test--open fixture nil :user "{reviewer}"
                                           :facts (plist-put (copy-sequence facts)
                                                             :from-fork t))
                :to-be 'peer)
        (expect 'completing-read :not :to-have-been-called))))

  (it "checks the implementing worktree in an agent review"
    (reviewnator-fixture-with-environment
      (spy-on 'reviewnator--implementing-candidates :and-return-value nil)
      (reviewnator-kind-test--open fixture nil :user "{agent}")
      (expect 'reviewnator--implementing-candidates :to-have-been-called)))

  (it "skips the implementing-worktree check in a peer review"
    (reviewnator-fixture-with-environment
      (spy-on 'reviewnator--implementing-candidates :and-return-value nil)
      (reviewnator-kind-test--open fixture nil :user "{reviewer}")
      (expect 'reviewnator--implementing-candidates :not :to-have-been-called))))

(defun reviewnator-kind-test--add-note (worktree instruction)
  "Store a whole-file note on edited.txt of WORKTREE with INSTRUCTION."
  (reviewnator-notes-add (reviewnator-git-dir worktree)
                       (list :origin 'file :side 'new :file "edited.txt" :old-file nil
                             :status 'modified :lines nil :code nil :diff nil
                             :instruction instruction :commit nil)))

(defun reviewnator-kind-test--kind (worktree)
  "Return the kind of the review of WORKTREE, from its `reviewnator.eld'."
  (reviewnator-git-kind (reviewnator-git-read-state (reviewnator-git-state-file worktree))))

(defun reviewnator-kind-test--set-kind (worktree kind)
  "Write KIND as the :kind of the review of WORKTREE."
  (let ((file (reviewnator-git-state-file worktree)))
    (reviewnator-git-write-state file (plist-put (reviewnator-git-read-state file) :kind kind))))

(describe "reviewnator-toggle-kind"
  :var (fixture worktree)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (reviewnator-fixture-create)))
  (after-each
    (reviewnator-status-fixture-kill-buffers)
    (when fixture (reviewnator-fixture-delete fixture)))

  (it "toggles the kind, redraws the header and keeps notes, sent marks and the target chat"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-status-fixture-open fixture))
      (let ((git-dir (reviewnator-git-dir worktree))
            (file (reviewnator-git-state-file worktree)))
        (reviewnator-kind-test--add-note worktree "Sent one.")
        (reviewnator-kind-test--add-note worktree "Unsent one.")
        (reviewnator-notes-mark-sent git-dir '(1) "c-impl" "CHM-513 build it")
        (reviewnator-git-write-state
         file (thread-first (reviewnator-git-read-state file)
                            (plist-put :target-chat "c-impl")
                            (plist-put :target-chat-title "CHM-513 build it")))
        (let ((notes (reviewnator-notes-read git-dir))
              (state (reviewnator-git-read-state file)))
          (reviewnator-status-fixture-show worktree)
          (call-interactively #'reviewnator-toggle-kind)
          (expect (reviewnator-kind-test--kind worktree) :to-be 'peer)
          (expect (reviewnator-status-fixture-heading 'reviewnator-header) :to-match "#1")
          (expect (buffer-string) :to-match "^Kind: +Peer review$")
          (expect (reviewnator-notes-read git-dir) :to-equal notes)
          (expect (map-delete (reviewnator-git-read-state file) :kind)
                  :to-equal (map-delete (copy-sequence state) :kind))
          (call-interactively #'reviewnator-toggle-kind)
          (expect (reviewnator-kind-test--kind worktree) :to-be 'agent)
          (expect (buffer-string) :to-match "^Kind: +Agent review$")
          (expect (reviewnator-notes-read git-dir) :to-equal notes)
          (expect (plist-get (reviewnator-git-read-state file) :target-chat)
                  :to-equal "c-impl")))))

  (it "is t in the Review group of the menu"
    (expect (plist-get (cdr (transient-get-suffix 'reviewnator-menu "t")) :command)
            :to-be 'reviewnator-toggle-kind)))

(describe "A peer review"
  :var (fixture worktree)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (reviewnator-fixture-create)))
  (after-each
    (reviewnator-status-fixture-kill-buffers)
    (when fixture (reviewnator-fixture-delete fixture)))

  (it "shows t always, and a and i only in an agent review"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-status-fixture-open fixture))
      (let ((default-directory (file-name-as-directory worktree)))
        (expect (reviewnator-kind-test--menu-keys) :to-contain "t")
        (expect (reviewnator-kind-test--menu-keys) :to-contain "a")
        (expect (reviewnator-kind-test--menu-keys) :to-contain "i")
        (reviewnator-kind-test--set-kind worktree 'peer)
        (expect (reviewnator-kind-test--menu-keys) :to-contain "t")
        (expect (reviewnator-kind-test--menu-keys) :not :to-contain "a")
        (expect (reviewnator-kind-test--menu-keys) :not :to-contain "i"))))

  (it "refuses attach and visit implementing file when called directly"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-status-fixture-open fixture))
      (reviewnator-kind-test--set-kind worktree 'peer)
      (reviewnator-status-fixture-show worktree)
      (spy-on 'reviewnator--chat-records)
      (spy-on 'reviewnator--implementing-candidates)
      (expect (call-interactively #'reviewnator-attach-chat)
              :to-throw 'user-error '("Not in a peer review"))
      (expect (call-interactively #'reviewnator-visit-implementing-file)
              :to-throw 'user-error '("Not in a peer review"))
      (expect 'reviewnator--chat-records :not :to-have-been-called)
      (expect 'reviewnator--implementing-candidates :not :to-have-been-called)))

  (it "points to a review note when typing in a read-only source buffer"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-status-fixture-open fixture))
      (reviewnator-kind-test--set-kind worktree 'peer)
      (spy-on 'reviewnator--implementing-candidates :and-return-value '("/tmp/impl"))
      (find-file (expand-file-name "edited.txt" worktree))
      (expect (reviewnator-status-fixture-press "a")
              :to-throw 'user-error
              '("Read-only: review worktree. Write a review note instead."))))

  (it "has no implementing-worktree line under the refresh report"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-status-fixture-open fixture))
      (reviewnator-kind-test--set-kind worktree 'peer)
      (spy-on 'reviewnator--implementing-candidates :and-return-value '("/tmp/impl"))
      (expect (reviewnator-implementing-check-text worktree) :to-be nil)
      (expect 'reviewnator--implementing-candidates :not :to-have-been-called))))

(defun reviewnator-kind-test--menu-keys ()
  "Return the keys of the suffixes of `reviewnator-menu' that show here.
They are the suffixes that Transient makes active in `default-directory',
with the `:if' predicates evaluated as when `C-c r' sets the menu up."
  (let ((transient--prefix (transient--init-prefix 'reviewnator-menu)))
    (mapcar (lambda (suffix) (oref suffix key))
            (seq-remove (lambda (suffix) (oref suffix inactive))
                        (transient--flatten-suffixes
                         (transient--init-suffixes 'reviewnator-menu))))))

(provide 'reviewnator-kind-test)
;;; reviewnator-kind-test.el ends here
