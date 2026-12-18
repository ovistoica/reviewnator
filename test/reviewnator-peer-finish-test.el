;;; reviewnator-peer-finish-test.el --- Tests of finishing a peer review -*- lexical-binding: t; -*-

;;; Commentary:

;; Finishing a peer review is one flow: confirm, post the unsent notes
;; (or copy or discard them), give the verdict, then remove the
;; worktree.  Tests on the fake host.  The finish of an agent review is
;; tested in `reviewnator-finish-test'.

;;; Code:

(require 'buttercup)
(require 'reviewnator)
(require 'reviewnator-fake-host
         (expand-file-name "reviewnator-fake-host"
                           (file-name-directory (or load-file-name buffer-file-name))))
(require 'reviewnator-status-fixture
         (expand-file-name "reviewnator-status-fixture"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defun reviewnator-peer-finish-test--open (fixture kind &rest fields)
  "Open FIXTURE's review of KIND on the fake host; return its worktree.
FIELDS go to `reviewnator-fake-host-setup'."
  (apply #'reviewnator-fake-host-setup fixture fields)
  (let* ((worktree (file-name-as-directory (reviewnator-status-fixture-open fixture)))
         (file (reviewnator-git-state-file worktree)))
    (reviewnator-git-write-state file (thread-first (reviewnator-git-read-state file)
                                                  (plist-put :host 'fake)
                                                  (plist-put :kind kind)))
    worktree))

(defun reviewnator-peer-finish-test--set-state (worktree key value)
  "Set KEY of `reviewnator.eld' of WORKTREE to VALUE."
  (let ((file (reviewnator-git-state-file worktree)))
    (reviewnator-git-write-state file (plist-put (reviewnator-git-read-state file) key value))))

(defun reviewnator-peer-finish-test--add-note (worktree instruction)
  "Add an unsent whole-file note with INSTRUCTION to the review WORKTREE."
  (reviewnator-notes-add (reviewnator-git-dir worktree)
                       (list :origin 'file :side 'new :file "edited.txt" :old-file nil
                             :status 'modified :lines nil :code nil :diff nil
                             :instruction instruction
                             :commit (reviewnator-fixture-git
                                      worktree "rev-parse" "refs/reviewnator/1/tip"))))

(defun reviewnator-peer-finish-test--refs (clone)
  "Return the names of the private refs of review 1 in CLONE."
  (split-string (reviewnator-fixture-git clone "for-each-ref" "--format=%(refname)"
                                       "refs/reviewnator/1/")
                "\n" t))

(defun reviewnator-peer-finish-test--finish (worktree)
  "Run `reviewnator-finish' from the status buffer of WORKTREE."
  (reviewnator-status-fixture-show worktree)
  (call-interactively #'reviewnator-finish))

(describe "Finishing a peer review, on the fake host"
  :var (fixture clone worktree prompts answers)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (reviewnator-fixture-create)
          clone (plist-get fixture :clone)
          prompts nil
          answers nil)
    (spy-on 'yes-or-no-p :and-return-value t)
    (spy-on 'completing-read :and-call-fake
            (lambda (prompt collection &rest args)
              (push (list prompt collection (nth 4 args)) prompts)
              (or (pop answers) (nth 4 args))))
    (spy-on 'browse-url)
    (spy-on 'display-warning))
  (after-each
    (reviewnator-status-fixture-kill-buffers)
    (when fixture (reviewnator-fixture-delete fixture)))

  (it "posts the unsent notes by default, asks for the verdict, then removes the worktree"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-peer-finish-test--open fixture 'peer)
            ;; Post first, as drafts, then past the waiting drafts to the verdict.
            answers '(nil nil "Give the verdict from Emacs anyway" nil))
      (reviewnator-peer-finish-test--add-note worktree "Fix it.")
      (reviewnator-peer-finish-test--add-note worktree "And this.")
      (expect (reviewnator-peer-finish-test--finish worktree) :to-equal worktree)
      (expect (car (last prompts))
              :to-equal '("#1 has 2 unsent review notes. What first (default Post first): "
                          ("Post first" "Copy as Markdown, then finish"
                           "Discard and finish" "Cancel")
                          "Post first"))
      (expect (mapcar #'cadr (plist-get reviewnator-fake-host :comments))
              :to-equal '(101 102))
      (expect (plist-get reviewnator-fake-host :verdicts) :to-equal '(request-changes))
      (expect (file-exists-p worktree) :not :to-be-truthy)
      (expect (reviewnator-peer-finish-test--refs clone) :to-equal nil)))

  (it "stops when a post fails, and removes nothing"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-peer-finish-test--open fixture 'peer :fail-comment 2))
      (reviewnator-peer-finish-test--add-note worktree "Fix it.")
      (reviewnator-peer-finish-test--add-note worktree "And this.")
      (expect (reviewnator-peer-finish-test--finish worktree) :to-throw 'user-error)
      (expect (seq-some (lambda (prompt) (string-prefix-p "Verdict" (car prompt))) prompts)
              :not :to-be-truthy)
      (expect (plist-get reviewnator-fake-host :verdicts) :to-be nil)
      (expect (file-exists-p worktree) :to-be-truthy)
      (expect (length (reviewnator-peer-finish-test--refs clone)) :to-equal 3)
      (expect (reviewnator-notes-unsent-count (reviewnator-git-dir worktree)) :to-equal 1)))

  (it "keeps the worktree and its state when the verdict fails, and a retry finishes"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-peer-finish-test--open fixture 'peer :fail '(verdict)))
      (find-file-noselect (expand-file-name "edited.txt" worktree))
      (expect (reviewnator-peer-finish-test--finish worktree)
              :to-throw 'user-error
              '("#1: verdict failed on the fake host: fake verdict failed"))
      (expect (file-exists-p worktree) :to-be-truthy)
      (expect (reviewnator-git-read-state (reviewnator-git-state-file worktree)) :to-be-truthy)
      (expect (length (reviewnator-peer-finish-test--refs clone)) :to-equal 3)
      (expect (get-file-buffer (expand-file-name "edited.txt" worktree)) :to-be-truthy)
      (setq reviewnator-fake-host (plist-put reviewnator-fake-host :fail nil))
      (expect (reviewnator-peer-finish-test--finish worktree) :to-equal worktree)
      (expect (plist-get reviewnator-fake-host :verdicts) :to-equal '(approve))
      (expect (file-exists-p worktree) :not :to-be-truthy)))

  (it "keeps the worktree when counting the waiting drafts fails"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-peer-finish-test--open
                      fixture 'peer :capabilities '(:publish-drafts t)
                      :fail '(waiting-drafts)))
      (expect (reviewnator-peer-finish-test--finish worktree)
              :to-throw 'user-error
              '("#1: Fake request failed on the fake host: fake waiting-drafts failed"))
      (expect (plist-get reviewnator-fake-host :verdicts) :to-be nil)
      (expect (file-exists-p worktree) :to-be-truthy)
      (expect (reviewnator-git-read-state (reviewnator-git-state-file worktree)) :to-be-truthy)
      (expect (length (reviewnator-peer-finish-test--refs clone)) :to-equal 3)))

  (it "gives the verdict about the reviewed commit, read from the clone when the worktree is gone"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-peer-finish-test--open fixture 'peer))
      (let ((tip (reviewnator-fixture-git clone "rev-parse" "refs/reviewnator/1/tip"))
            (git-dir (reviewnator-git-dir worktree)))
        (delete-directory worktree t)
        (expect (reviewnator-finish-review (list :git-dir git-dir :worktree worktree))
                :to-equal worktree)
        (expect (plist-get reviewnator-fake-host :verdicts) :to-equal '(approve))
        (expect (plist-get reviewnator-fake-host :verdict-commits) :to-equal (list tip)))))

  (it "finishes without a verdict call on No verdict"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-peer-finish-test--open fixture 'peer)
            answers '("No verdict"))
      (reviewnator-peer-finish-test--finish worktree)
      (expect (caar prompts) :to-equal "Verdict on #1 (default Approve): ")
      (expect (plist-get reviewnator-fake-host :verdicts) :to-be nil)
      (expect (file-exists-p worktree) :not :to-be-truthy)))

  (it "warns on No verdict that the waiting drafts stay hidden, and finishes"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-peer-finish-test--open
                      fixture 'peer :capabilities '(:publish-drafts t) :waiting-drafts 3)
            answers '("No verdict"))
      (spy-on 'message)
      (reviewnator-peer-finish-test--finish worktree)
      (expect 'message :to-have-been-called-with
              "%s %s visible only to you" "3 draft comments" "stay")
      (expect (plist-get reviewnator-fake-host :verdicts) :to-be nil)
      (expect (file-exists-p worktree) :not :to-be-truthy)))

  (it "finishes without a verdict call when the browser is chosen for waiting drafts"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-peer-finish-test--open fixture 'peer))
      (reviewnator-peer-finish-test--add-note worktree "Fix it.")
      (reviewnator-peer-finish-test--finish worktree)
      (expect (caar prompts) :to-match "\\`1 draft comment is waiting\\. ")
      (expect 'browse-url :to-have-been-called-with "fake:fixture/repo/1")
      (expect (length (plist-get reviewnator-fake-host :comments)) :to-equal 1)
      (expect (plist-get reviewnator-fake-host :verdicts) :to-be nil)
      (expect (file-exists-p worktree) :not :to-be-truthy)))

  (it "asks for the verdict after Copy as Markdown, then finish"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-peer-finish-test--open fixture 'peer)
            answers '("Copy as Markdown, then finish" "Approve"))
      (reviewnator-peer-finish-test--add-note worktree "Fix it.")
      (reviewnator-peer-finish-test--finish worktree)
      (expect (current-kill 0) :to-match "Fix it\\.")
      (expect (plist-get reviewnator-fake-host :comments) :to-be nil)
      (expect (plist-get reviewnator-fake-host :verdicts) :to-equal '(approve))
      (expect (file-exists-p worktree) :not :to-be-truthy)))

  (it "keeps everything on Cancel, with no verdict"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-peer-finish-test--open fixture 'peer)
            answers '("Cancel"))
      (reviewnator-peer-finish-test--add-note worktree "Fix it.")
      (expect (reviewnator-peer-finish-test--finish worktree) :to-equal nil)
      (expect (length prompts) :to-equal 1)
      (expect (file-exists-p worktree) :to-be-truthy)))

  (it "asks for no verdict on a merged pull request"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-peer-finish-test--open fixture 'peer))
      (reviewnator-peer-finish-test--set-state worktree :state 'merged)
      (reviewnator-peer-finish-test--finish worktree)
      (expect prompts :to-be nil)
      (expect (plist-get reviewnator-fake-host :verdicts) :to-be nil)
      (expect (file-exists-p worktree) :not :to-be-truthy)))

  (it "asks for no verdict in an agent review, and offers Submit first"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-peer-finish-test--open fixture 'agent)
            answers '("Discard and finish"))
      (reviewnator-peer-finish-test--add-note worktree "Fix it.")
      (reviewnator-peer-finish-test--finish worktree)
      (expect prompts
              :to-equal '(("#1 has 1 unsent review note. What first (default Submit first): "
                           ("Submit first" "Copy as Markdown, then finish"
                            "Discard and finish" "Cancel")
                           "Submit first")))
      (expect (plist-get reviewnator-fake-host :comments) :to-be nil)
      (expect (plist-get reviewnator-fake-host :verdicts) :to-be nil)
      (expect (file-exists-p worktree) :not :to-be-truthy))))

(provide 'reviewnator-peer-finish-test)
;;; reviewnator-peer-finish-test.el ends here
