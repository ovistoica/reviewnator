;;; reviewnator-source-test.el --- Tests of source buffers -*- lexical-binding: t; -*-

;;; Commentary:

;; Ticket 27: read-only source buffers of a review worktree, finding the
;; implementing worktree, visiting the same code there, and the check of
;; the implementing worktree at open and after a refresh.  Pure tests of
;; the choice among `git worktree list --porcelain' entries; the others run
;; against the git fixture and are skipped below git 2.43.

;;; Code:

(require 'buttercup)
(require 'reviewnator)
(require 'reviewnator-status-fixture
         (expand-file-name "reviewnator-status-fixture"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defconst reviewnator-source-test--porcelain
  (concat "worktree /src/kapital\nHEAD 1111111111111111111111111111111111111111\n"
          "branch refs/heads/main\n\n"
          "worktree /src/kapital-worktrees/review-14593\n"
          "HEAD 2222222222222222222222222222222222222222\ndetached\nlocked\n\n"
          "worktree /src/kapital-worktrees/chm-513\n"
          "HEAD 3333333333333333333333333333333333333333\n"
          "branch refs/heads/CHM-513-change-report-part-currencies\n\n"
          "worktree /src/kapital-worktrees/chm-513-b\n"
          "HEAD 4444444444444444444444444444444444444444\n"
          "branch refs/heads/CHM-513-follow-up\n\n"
          "worktree /src/kapital-worktrees/chm-5130\n"
          "HEAD 5555555555555555555555555555555555555555\n"
          "branch refs/heads/CHM-5130-other-ticket\n\n"
          "worktree /src/kapital-worktrees/chore\n"
          "HEAD 6666666666666666666666666666666666666666\n"
          "branch refs/heads/chore/agent-env-retro\n\n")
  "Output of `git worktree list --porcelain' in a clone with several worktrees.")

(describe "reviewnator-git-implementing-worktrees"
  (it "returns the worktree whose branch is exactly the source branch"
    (expect (reviewnator-git-implementing-worktrees
             reviewnator-source-test--porcelain "CHM-513-change-report-part-currencies")
            :to-equal '("/src/kapital-worktrees/chm-513")))

  (it "finds a branch without a Jira key by its exact name"
    (expect (reviewnator-git-implementing-worktrees
             reviewnator-source-test--porcelain "chore/agent-env-retro")
            :to-equal '("/src/kapital-worktrees/chore")))

  (it "falls back to every branch that starts with the Jira key of the source branch"
    (expect (reviewnator-git-implementing-worktrees
             reviewnator-source-test--porcelain "CHM-513-renamed-on-bitbucket")
            :to-equal '("/src/kapital-worktrees/chm-513" "/src/kapital-worktrees/chm-513-b")))

  (it "does not take a longer ticket number for the Jira key"
    (expect (reviewnator-git-implementing-worktrees
             reviewnator-source-test--porcelain "CHM-513-renamed-on-bitbucket")
            :not :to-contain "/src/kapital-worktrees/chm-5130"))

  (it "returns nil when no branch matches, and for a branch without a key"
    (expect (reviewnator-git-implementing-worktrees
             reviewnator-source-test--porcelain "OH-1-nothing")
            :to-equal nil)
    (expect (reviewnator-git-implementing-worktrees
             reviewnator-source-test--porcelain "chore-agents-sync-hooks")
            :to-equal nil)))

(defun reviewnator-source-test--agent-commit (fixture message change)
  "Let the agent of FIXTURE call CHANGE in its clone, commit with MESSAGE and push."
  (let ((agent (plist-get fixture :agent)))
    (let ((default-directory (file-name-as-directory agent)))
      (funcall change))
    (reviewnator-fixture-git agent "add" "-A")
    (reviewnator-fixture-git agent "commit" "-q" "-m" message)
    (reviewnator-fixture-git agent "push" "-q" "origin" (plist-get fixture :source))))

(defun reviewnator-source-test--visit (worktree file)
  "Visit FILE of WORKTREE with `find-file-noselect' and make its buffer current."
  (set-buffer (find-file-noselect (expand-file-name file worktree))))

(defun reviewnator-source-test--add-implementing (fixture &optional branch)
  "Add to FIXTURE's clone a worktree on BRANCH, as an agent's worktree.
BRANCH defaults to the source branch and starts at its tip.  Return
the directory of the new worktree."
  (let* ((branch (or branch (plist-get fixture :source)))
         (directory (expand-file-name (concat "repo-worktrees/"
                                              (replace-regexp-in-string "/" "-" branch))
                                      (plist-get fixture :root))))
    (reviewnator-fixture-git (plist-get fixture :clone) "worktree" "add" "-q" "-b" branch
                           directory (concat "origin/" (plist-get fixture :source)))
    directory))

(describe "A source buffer of a review worktree"
  :var (fixture worktree)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (reviewnator-fixture-create)))
  (after-each
    (reviewnator-status-fixture-kill-buffers)
    (when fixture (reviewnator-fixture-delete fixture)))

  (it "opens read-only in reviewnator-source-mode, not in view-mode"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-status-fixture-open fixture))
      (let ((view-read-only t))
        (reviewnator-source-test--visit worktree "edited.txt"))
      (expect reviewnator-source-mode :to-be-truthy)
      (expect buffer-read-only :to-be-truthy)
      (expect view-mode :not :to-be-truthy)))

  (it "leaves files outside a review worktree alone"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-status-fixture-open fixture))
      (reviewnator-source-test--visit (plist-get fixture :clone) "edited.txt")
      (expect reviewnator-source-mode :not :to-be-truthy)
      (expect buffer-read-only :not :to-be-truthy)))

  (it "points to C-c r i when a character is typed, and the implementing worktree exists"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-status-fixture-open fixture))
      (reviewnator-source-test--add-implementing fixture)
      (reviewnator-source-test--visit worktree "edited.txt")
      (expect (reviewnator-status-fixture-press "a")
              :to-throw 'user-error
              '("Read-only. Type C-c r i to visit the implementing worktree"))
      (expect (buffer-modified-p) :not :to-be-truthy)))

  (it "points to a review note when there is no implementing worktree"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-status-fixture-open fixture))
      (reviewnator-source-test--visit worktree "edited.txt")
      (expect (reviewnator-status-fixture-press "a")
              :to-throw 'user-error
              '("Read-only: review worktree. Write a review note instead."))))

  (it "keeps the plain read-only error for other edit commands"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-status-fixture-open fixture))
      (reviewnator-source-test--visit worktree "edited.txt")
      (expect (reviewnator-status-fixture-press "C-d") :to-throw 'buffer-read-only)
      (expect (reviewnator-status-fixture-press "C-y") :to-throw 'buffer-read-only)))

  (it "types normally once the reviewer makes the buffer writable"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-status-fixture-open fixture))
      (reviewnator-source-test--visit worktree "edited.txt")
      (read-only-mode -1)
      (reviewnator-status-fixture-press "a")
      (expect (buffer-substring-no-properties (point-min) (line-end-position))
              :to-equal "aedited line 1")))

  (it "opens the review menu with C-c r, which offers i"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-status-fixture-open fixture))
      (reviewnator-source-test--visit worktree "edited.txt")
      (expect (key-binding (kbd "C-c r")) :to-be 'reviewnator-menu)
      (expect (plist-get (cdr (transient-get-suffix 'reviewnator-menu "i")) :command)
              :to-be 'reviewnator-visit-implementing-file)))

  (it "stays read-only after a revert, as a refresh does"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-status-fixture-open fixture))
      (reviewnator-source-test--visit worktree "edited.txt")
      (revert-buffer t t t)
      (expect buffer-read-only :to-be-truthy)
      (revert-buffer t t)
      (expect reviewnator-source-mode :to-be-truthy)
      (expect buffer-read-only :to-be-truthy)))

  ;; Open check 8.  clj-refactor is not a dependency of the package, so a
  ;; stand-in takes the place of `cljr--add-ns-if-blank-clj-file'.  Read in
  ;; elpa/clj-refactor-20260716.1545/clj-refactor.el:1442-1451: clj-refactor
  ;; adds it with `(add-hook 'find-file-hook ...)', at the default depth 0,
  ;; and it inserts an `ns' form into an empty Clojure file buffer inside
  ;; `ignore-errors', so a read-only buffer stays empty.  The stand-in does
  ;; the same.
  (it "turns read-only on before a find-file-hook entry at the default depth runs"
    (reviewnator-fixture-with-environment
      (reviewnator-source-test--agent-commit
       fixture "pr: an empty Clojure file"
       (lambda ()
         (make-directory "src" t)
         (write-region "" nil "src/empty.clj")))
      (setq worktree (reviewnator-status-fixture-open fixture))
      (let ((stand-in (lambda ()
                        (when (and buffer-file-name
                                   (string-suffix-p ".clj" buffer-file-name)
                                   (= (point-min) (point-max)))
                          (ignore-errors (insert "(ns empty)\n"))))))
        (unwind-protect
            (progn
              (add-hook 'find-file-hook stand-in)
              (reviewnator-source-test--visit worktree "src/empty.clj"))
          (remove-hook 'find-file-hook stand-in)))
      (expect reviewnator-source-mode :to-be-truthy)
      (expect (buffer-string) :to-equal "")
      (expect (buffer-modified-p) :not :to-be-truthy))))

(defun reviewnator-source-test--edit (file change)
  "Call CHANGE in a buffer with the text of FILE, then write it back."
  (let ((text (with-temp-buffer
                (insert-file-contents file)
                (goto-char (point-min))
                (funcall change)
                (buffer-string))))
    (with-temp-file file (insert text))))

(defun reviewnator-source-test--delete-lines (file from count)
  "Delete COUNT lines of FILE, starting at line FROM."
  (reviewnator-source-test--edit
   file (lambda ()
          (forward-line (1- from))
          (delete-region (point) (progn (forward-line count) (point))))))

(defun reviewnator-source-test--line ()
  "Return the text of the current line."
  (buffer-substring-no-properties (line-beginning-position) (line-end-position)))

(defun reviewnator-source-test--goto-line (line)
  "Move point to the start of LINE."
  (goto-char (point-min))
  (forward-line (1- line)))

(describe "reviewnator-visit-implementing-file"
  :var (fixture worktree implementing)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (reviewnator-fixture-create)))
  (after-each
    (reviewnator-status-fixture-kill-buffers)
    (when fixture (reviewnator-fixture-delete fixture)))

  (it "visits the same code after unpushed commits and uncommitted edits there"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-status-fixture-open fixture)
            implementing (reviewnator-source-test--add-implementing fixture))
      (let ((file (expand-file-name "edited.txt" implementing)))
        (reviewnator-source-test--edit file (lambda () (insert "a\nb\nc\n")))
        (reviewnator-fixture-git implementing "commit" "-q" "-a" "-m" "agent: not pushed")
        (reviewnator-source-test--edit file (lambda () (insert "uncommitted\n"))))
      (reviewnator-source-test--visit worktree "edited.txt")
      (reviewnator-source-test--goto-line 30)
      (call-interactively #'reviewnator-visit-implementing-file)
      (expect buffer-file-name :to-equal (expand-file-name "edited.txt" implementing))
      (expect (line-number-at-pos) :to-equal 34)
      (expect (reviewnator-source-test--line) :to-equal "edited line 30 CHANGED BY PR")
      (expect buffer-read-only :not :to-be-truthy)))

  (it "visits the line of a hunk to review and of a reviewed hunk in the status buffer"
    (reviewnator-fixture-with-environment
      (reviewnator-source-test--agent-commit
       fixture "pr: two lines at the top"
       (lambda () (reviewnator-source-test--edit "edited.txt" (lambda () (insert "x\ny\n")))))
      (setq worktree (reviewnator-status-fixture-open fixture)
            implementing (reviewnator-source-test--add-implementing fixture))
      (reviewnator-status-fixture-show worktree)
      (let ((status (current-buffer))
            (hunk (lambda (type n) (nth n (reviewnator-status-fixture-hunks type "edited.txt")))))
        ;; Review the hunk of line 30; the hunk with the two new lines stays
        ;; to review, so the reviewed hunk's index line is 2 less.
        (reviewnator-status-fixture-goto (funcall hunk 'unstaged 1))
        (reviewnator-status-fixture-press "s")
        (dolist (type '(unstaged staged))
          (set-buffer status)
          (let ((section (funcall hunk type 0)))
            (goto-char (oref section content))
            (re-search-forward (if (eq type 'unstaged)
                                   "^\\+edited line 5 CHANGED BY PR$"
                                 "^\\+edited line 30 CHANGED BY PR$"))
            (beginning-of-line))
          (call-interactively #'reviewnator-visit-implementing-file)
          (expect buffer-file-name :to-equal (expand-file-name "edited.txt" implementing))
          (expect (reviewnator-source-test--line)
                  :to-equal (if (eq type 'unstaged)
                                "edited line 5 CHANGED BY PR"
                              "edited line 30 CHANGED BY PR"))))))

  (it "visits the file of a file section"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-status-fixture-open fixture)
            implementing (reviewnator-source-test--add-implementing fixture))
      (reviewnator-status-fixture-show worktree)
      (reviewnator-status-fixture-goto
       (reviewnator-status-fixture-file-section 'unstaged "renamed-new.txt"))
      (call-interactively #'reviewnator-visit-implementing-file)
      (expect buffer-file-name :to-equal (expand-file-name "renamed-new.txt" implementing))))

  ;; Open check 10.  `magit-diff-visit--offset' maps a removed line to the
  ;; first line after the removed block.  At the end of the file that line
  ;; is past the last line, so the package clamps it.
  (it "maps a line that the agent removed to the line after the removed block"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-status-fixture-open fixture)
            implementing (reviewnator-source-test--add-implementing fixture))
      (reviewnator-source-test--delete-lines (expand-file-name "edited.txt" implementing) 40 3)
      (reviewnator-source-test--visit worktree "edited.txt")
      (reviewnator-source-test--goto-line 41)
      (call-interactively #'reviewnator-visit-implementing-file)
      (expect (reviewnator-source-test--line) :to-equal "edited line 43")))

  (it "maps a removed line at the end of the file to the last line"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-status-fixture-open fixture)
            implementing (reviewnator-source-test--add-implementing fixture))
      (reviewnator-source-test--delete-lines (expand-file-name "edited.txt" implementing) 58 3)
      (reviewnator-source-test--visit worktree "edited.txt")
      (reviewnator-source-test--goto-line 59)
      (call-interactively #'reviewnator-visit-implementing-file)
      (expect (reviewnator-source-test--line) :to-equal "edited line 57")
      (expect (line-number-at-pos) :to-equal 57)))

  (it "says when there is no implementing worktree"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-status-fixture-open fixture))
      (reviewnator-source-test--visit worktree "edited.txt")
      (expect (call-interactively #'reviewnator-visit-implementing-file)
              :to-throw 'user-error '("No implementing worktree for feature/the-pr"))))

  (it "first offers to complete or undo an interrupted refresh"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-status-fixture-open fixture))
      (spy-on 'reviewnator-check-interrupted)
      (reviewnator-source-test--visit worktree "edited.txt")
      (expect (call-interactively #'reviewnator-visit-implementing-file)
              :to-throw 'user-error '("No implementing worktree for feature/the-pr"))
      (expect 'reviewnator-check-interrupted :to-have-been-called-with
              (file-name-as-directory worktree))))

  (it "asks which worktree when several match the Jira key"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-status-fixture-open fixture))
      (let ((file (reviewnator-git-state-file worktree)))
        (reviewnator-git-write-state
         file (plist-put (reviewnator-git-read-state file) :source "CHM-513-on-bitbucket")))
      (reviewnator-source-test--add-implementing fixture "CHM-513-first")
      (setq implementing (reviewnator-source-test--add-implementing fixture "CHM-513-second"))
      (spy-on 'completing-read :and-return-value (abbreviate-file-name implementing))
      (reviewnator-source-test--visit worktree "edited.txt")
      (call-interactively #'reviewnator-visit-implementing-file)
      (expect 'completing-read :to-have-been-called)
      (expect buffer-file-name :to-equal (expand-file-name "edited.txt" implementing)))))

(describe "reviewnator-implementing-text"
  (it "says how many commits the implementing worktree is ahead"
    (expect (reviewnator-implementing-text 'bitbucket 2 nil)
            :to-equal (concat "The implementing worktree is 2 commits ahead of Bitbucket. "
                              "This review shows Bitbucket."))
    (expect (reviewnator-implementing-text 'bitbucket 1 nil)
            :to-equal (concat "The implementing worktree is 1 commit ahead of Bitbucket. "
                              "This review shows Bitbucket.")))

  (it "says when it has uncommitted changes, after the commits"
    (expect (reviewnator-implementing-text 'bitbucket 0 t)
            :to-equal "The implementing worktree has uncommitted changes.")
    (expect (reviewnator-implementing-text 'bitbucket 2 t)
            :to-equal (concat "The implementing worktree is 2 commits ahead of Bitbucket. "
                              "This review shows Bitbucket. "
                              "The implementing worktree has uncommitted changes.")))

  (it "says nothing when the implementing worktree equals Bitbucket"
    (expect (reviewnator-implementing-text 'bitbucket 0 nil) :to-equal nil))

  (it "names the code host of the review"
    (cl-defmethod reviewnator-host-name ((_host (eql source-test))) "Elsewhere")
    (expect (reviewnator-implementing-text 'source-test 1 nil)
            :to-equal (concat "The implementing worktree is 1 commit ahead of Elsewhere. "
                              "This review shows Elsewhere."))))

(defun reviewnator-source-test--messages ()
  "Return the texts of the calls of the `message' spy."
  (delq nil (mapcar (lambda (args) (and (car args) (apply #'format-message args)))
                    (spy-calls-all-args 'message))))

(describe "The check of the implementing worktree"
  :var (fixture clone implementing)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (reviewnator-fixture-create)
          clone (file-name-as-directory (plist-get fixture :clone)))
    (spy-on 'reviewnator-magit-show)
    (spy-on 'message :and-call-through))
  (after-each
    (reviewnator-status-fixture-kill-buffers)
    (when fixture (reviewnator-fixture-delete fixture)))

  (it "says at open that the implementing worktree is ahead and has uncommitted changes"
    (reviewnator-fixture-with-environment
      (setq implementing (reviewnator-source-test--add-implementing fixture))
      (dotimes (n 2)
        (reviewnator-fixture-git implementing "commit" "-q" "--allow-empty"
                               "-m" (format "agent: not pushed %d" n)))
      (reviewnator-fixture-change-line (expand-file-name "other.txt" implementing)
                                     "other" 3 "UNCOMMITTED")
      (spy-on 'reviewnator-bitbucket--api
              :and-return-value (reviewnator-fixture-pull-request fixture))
      (let ((reviewnator-clone-directories `(("fixture/repo" . ,clone))))
        (reviewnator-open (reviewnator-fixture-link fixture)))
      (expect (car (last (reviewnator-source-test--messages)))
              :to-equal (concat "The implementing worktree is 2 commits ahead of Bitbucket. "
                                "This review shows Bitbucket. "
                                "The implementing worktree has uncommitted changes."))))

  (it "ignores untracked files and says nothing when the worktree equals Bitbucket"
    (reviewnator-fixture-with-environment
      (setq implementing (reviewnator-source-test--add-implementing fixture))
      (write-region "scratch\n" nil (expand-file-name "untracked.txt" implementing))
      (spy-on 'reviewnator-bitbucket--api
              :and-return-value (reviewnator-fixture-pull-request fixture))
      (let ((reviewnator-clone-directories `(("fixture/repo" . ,clone))))
        (reviewnator-open (reviewnator-fixture-link fixture)))
      (expect (seq-filter (lambda (text) (string-match-p "implementing" text))
                          (reviewnator-source-test--messages))
              :to-equal nil)))

  (it "runs after a refresh, on a second line of the report's message"
    (reviewnator-fixture-with-environment
      (let ((worktree (reviewnator-fixture-open-reviewed fixture)))
        (setq implementing (reviewnator-source-test--add-implementing fixture))
        (reviewnator-fixture-git implementing "commit" "-q" "--allow-empty" "-m" "agent: one")
        (spy-on 'reviewnator-bitbucket--api
                :and-return-value (reviewnator-fixture-pull-request fixture))
        (let ((default-directory worktree))
          (reviewnator-refresh))
        (expect (car (last (reviewnator-source-test--messages)))
                :to-equal (concat "#1 is up to date\n"
                                  "The implementing worktree is 1 commit ahead of "
                                  "Bitbucket. This review shows Bitbucket."))
        (expect (plist-get (plist-get (reviewnator-git-read-state
                                       (reviewnator-git-state-file worktree))
                                      :last-refresh)
                           :report)
                :to-equal "#1 is up to date")))))

(provide 'reviewnator-source-test)
;;; reviewnator-source-test.el ends here
