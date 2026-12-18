;;; reviewnator-finish-test.el --- Tests of finishing a review -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests of `reviewnator-finish' and `reviewnator-finish-review' on the
;; fixture review: the question, the offer for unsent notes, what is
;; removed, and a review whose worktree directory is gone.  The git step
;; itself is tested in `reviewnator-git-test'.

;;; Code:

(require 'buttercup)
(require 'reviewnator-status-fixture
         (expand-file-name "reviewnator-status-fixture"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defun reviewnator-finish-test--refs (clone id)
  "Return the names of the private refs of review ID in CLONE."
  (split-string (reviewnator-fixture-git clone "for-each-ref" "--format=%(refname)"
                                       (format "refs/reviewnator/%s/" id))
                "\n" t))

(defun reviewnator-finish-test--worktree-buffers (worktree)
  "Return the names of the live buffers whose directory or file is in WORKTREE.
Names are compared, so this works also when WORKTREE is gone."
  (let ((prefix (file-name-as-directory (expand-file-name worktree))))
    (mapcar #'buffer-name
            (seq-filter (lambda (buffer)
                          (with-current-buffer buffer
                            (or (and buffer-file-name
                                     (string-prefix-p prefix
                                                      (expand-file-name buffer-file-name)))
                                (string-prefix-p prefix
                                                 (expand-file-name default-directory)))))
                        (buffer-list)))))

(defun reviewnator-finish-test--add-note (worktree instruction)
  "Add an unsent whole-file note with INSTRUCTION to the review WORKTREE.
Return its id."
  (plist-get (reviewnator-notes-add (reviewnator-git-dir worktree)
                                  (list :origin 'file :side 'new :file "edited.txt"
                                        :old-file nil :status 'modified :lines nil
                                        :code nil :diff nil :instruction instruction
                                        :commit (reviewnator-fixture-git
                                                 worktree "rev-parse" "refs/reviewnator/1/tip")))
             :id))

(describe "reviewnator-finish"
  :var (fixture clone worktree)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (require 'reviewnator)
    (setq fixture (reviewnator-fixture-create)
          clone (plist-get fixture :clone))
    (reviewnator-fixture-with-environment
      (setq worktree (file-name-as-directory (reviewnator-status-fixture-open fixture)))))
  (after-each
    (reviewnator-status-fixture-kill-buffers)
    (when fixture (reviewnator-fixture-delete fixture)))

  (it "asks, then removes the worktree, its refs and every buffer of it"
    (reviewnator-fixture-with-environment
      (spy-on 'yes-or-no-p :and-return-value t)
      (find-file-noselect (expand-file-name "edited.txt" worktree))
      (let ((other (find-file-noselect (expand-file-name "edited.txt" clone))))
        (reviewnator-status-fixture-show worktree)
        (expect (reviewnator-finish-test--worktree-buffers worktree) :to-be-truthy)
        (call-interactively #'reviewnator-finish)
        (expect 'yes-or-no-p :to-have-been-called-with
                "Finish review #1 and remove its worktree? ")
        (expect (file-exists-p worktree) :not :to-be-truthy)
        (expect (reviewnator-finish-test--refs clone 1) :to-equal nil)
        (expect (reviewnator-git-reviews clone) :to-equal nil)
        (expect (reviewnator-finish-test--worktree-buffers worktree) :to-equal nil)
        (expect (buffer-live-p other) :to-be-truthy)
        (kill-buffer other))))

  (it "changes nothing on no"
    (reviewnator-fixture-with-environment
      (spy-on 'yes-or-no-p :and-return-value nil)
      (spy-on 'completing-read)
      (reviewnator-finish-test--add-note worktree "Fix it.")
      (reviewnator-status-fixture-show worktree)
      (expect (call-interactively #'reviewnator-finish) :to-equal nil)
      (expect 'completing-read :not :to-have-been-called)
      (expect (file-exists-p worktree) :to-be-truthy)
      (expect (length (reviewnator-finish-test--refs clone 1)) :to-equal 3)
      (expect (reviewnator-finish-test--worktree-buffers worktree) :to-be-truthy)))

  (it "removes sent notes without a question"
    (reviewnator-fixture-with-environment
      (spy-on 'yes-or-no-p :and-return-value t)
      (spy-on 'completing-read)
      (let ((id (reviewnator-finish-test--add-note worktree "Fix it.")))
        (reviewnator-notes-mark-sent (reviewnator-git-dir worktree) (list id) 'copied "copied"))
      (reviewnator-status-fixture-show worktree)
      (call-interactively #'reviewnator-finish)
      (expect 'completing-read :not :to-have-been-called)
      (expect (file-exists-p worktree) :not :to-be-truthy)))

  (it "offers submit first by default when unsent notes remain, which cancels the finish"
    (reviewnator-fixture-with-environment
      (spy-on 'yes-or-no-p :and-return-value t)
      (spy-on 'completing-read :and-call-fake
              (lambda (_prompt _choices &rest args) (nth 4 args)))
      (spy-on 'reviewnator-submit)
      (reviewnator-finish-test--add-note worktree "Fix it.")
      (reviewnator-finish-test--add-note worktree "And this.")
      (reviewnator-status-fixture-show worktree)
      (expect (call-interactively #'reviewnator-finish) :to-equal nil)
      (expect (spy-calls-args-for 'completing-read 0)
              :to-equal (list "#1 has 2 unsent review notes. What first (default Submit first): "
                              '("Submit first" "Copy as Markdown, then finish"
                                "Discard and finish" "Cancel")
                              nil t nil nil "Submit first"))
      (expect 'reviewnator-submit :to-have-been-called)
      (expect (file-exists-p worktree) :to-be-truthy)
      (expect (length (reviewnator-finish-test--refs clone 1)) :to-equal 3)))

  (it "copies the unsent notes as Markdown, marking them sent, then finishes"
    (reviewnator-fixture-with-environment
      (spy-on 'yes-or-no-p :and-return-value t)
      (spy-on 'completing-read :and-return-value "Copy as Markdown, then finish")
      (reviewnator-finish-test--add-note worktree "Fix it.")
      (let ((git-dir (reviewnator-git-dir worktree)))
        (spy-on 'reviewnator-notes-mark-sent :and-call-through)
        (reviewnator-status-fixture-show worktree)
        (call-interactively #'reviewnator-finish)
        (expect 'reviewnator-notes-mark-sent :to-have-been-called-with
                git-dir '(1) 'copied "copied"))
      (expect (current-kill 0) :to-match "\\`## Review of PR #1: The fixture pull request\n")
      (expect (current-kill 0) :to-match "\n### 1\\. `edited\\.txt` (whole file)\n\nFix it\\.")
      (expect (file-exists-p worktree) :not :to-be-truthy)
      (expect (reviewnator-finish-test--refs clone 1) :to-equal nil)))

  (it "discards the unsent notes and finishes"
    (reviewnator-fixture-with-environment
      (spy-on 'yes-or-no-p :and-return-value t)
      (spy-on 'completing-read :and-return-value "Discard and finish")
      (spy-on 'kill-new)
      (reviewnator-finish-test--add-note worktree "Fix it.")
      (reviewnator-status-fixture-show worktree)
      (call-interactively #'reviewnator-finish)
      (expect 'kill-new :not :to-have-been-called)
      (expect (file-exists-p worktree) :not :to-be-truthy)
      (expect (reviewnator-git-reviews clone) :to-equal nil)))

  (it "keeps everything on Cancel"
    (reviewnator-fixture-with-environment
      (spy-on 'yes-or-no-p :and-return-value t)
      (spy-on 'completing-read :and-return-value "Cancel")
      (reviewnator-finish-test--add-note worktree "Fix it.")
      (reviewnator-status-fixture-show worktree)
      (expect (call-interactively #'reviewnator-finish) :to-equal nil)
      (expect (file-exists-p worktree) :to-be-truthy)
      (expect (reviewnator-notes-unsent-count (reviewnator-git-dir worktree)) :to-equal 1)
      (expect (length (reviewnator-finish-test--refs clone 1)) :to-equal 3)))

  (it "calls the finish functions with the worktree before the buffers go"
    (reviewnator-fixture-with-environment
      (spy-on 'yes-or-no-p :and-return-value t)
      (let* ((buffers-then 'unset)
             (reviewnator-finish-functions
              (list (lambda (_dir) (error "LSP is not running"))
                    (lambda (dir)
                      (setq buffers-then (list dir (file-exists-p dir)
                                               (and (reviewnator-finish-test--worktree-buffers
                                                     dir)
                                                    t)))))))
        (reviewnator-status-fixture-show worktree)
        (call-interactively #'reviewnator-finish)
        (expect buffers-then :to-equal (list worktree nil t))
        (expect (reviewnator-finish-test--worktree-buffers worktree) :to-equal nil))))

  (it "first offers to complete or undo an interrupted refresh"
    (reviewnator-fixture-with-environment
      (spy-on 'reviewnator-check-interrupted)
      (spy-on 'yes-or-no-p :and-return-value nil)
      (reviewnator-status-fixture-show worktree)
      (call-interactively #'reviewnator-finish)
      (expect 'reviewnator-check-interrupted :to-have-been-called-with worktree)))

  (it "does nothing on Bitbucket"
    (reviewnator-fixture-with-environment
      (spy-on 'reviewnator-bitbucket--api)
      (spy-on 'yes-or-no-p :and-return-value t)
      (reviewnator-status-fixture-show worktree)
      (call-interactively #'reviewnator-finish)
      (expect 'reviewnator-bitbucket--api :not :to-have-been-called)))

  (it "refuses outside a review worktree"
    (let ((default-directory clone))
      (expect (call-interactively #'reviewnator-finish)
              :to-throw 'user-error '("Not in a review worktree"))))

  (it "is f in the Review group of the menu"
    (expect (plist-get (cdr (transient-get-suffix 'reviewnator-menu "f")) :command)
            :to-be 'reviewnator-finish)))

(describe "reviewnator-finish-review on a review whose worktree is gone"
  :var (fixture clone worktree review)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (require 'reviewnator)
    (setq fixture (reviewnator-fixture-create)
          clone (plist-get fixture :clone))
    (reviewnator-fixture-with-environment
      (setq worktree (file-name-as-directory (reviewnator-status-fixture-open fixture)))
      (reviewnator-finish-test--add-note worktree "Fix it.")
      (delete-directory worktree t)
      (let ((listed (car (reviewnator-git-reviews clone))))
        (setq review (list :git-dir (plist-get listed :git-dir)
                           :worktree (plist-get listed :worktree))))))
  (after-each
    (reviewnator-status-fixture-kill-buffers)
    (when fixture (reviewnator-fixture-delete fixture)))

  (it "does not offer submit, and cancels by default"
    (reviewnator-fixture-with-environment
      (spy-on 'yes-or-no-p :and-return-value t)
      (spy-on 'completing-read :and-call-fake
              (lambda (_prompt _choices &rest args) (nth 4 args)))
      (expect (reviewnator-finish-review review) :to-equal nil)
      (expect (spy-calls-args-for 'completing-read 0)
              :to-equal (list "#1 has 1 unsent review note. What first (default Cancel): "
                              '("Copy as Markdown, then finish" "Discard and finish" "Cancel")
                              nil t nil nil "Cancel"))
      (expect (reviewnator-git-reviews clone) :to-be-truthy)))

  (it "copies the notes and removes the admin directory and the refs"
    (reviewnator-fixture-with-environment
      (spy-on 'yes-or-no-p :and-return-value t)
      (spy-on 'completing-read :and-return-value "Copy as Markdown, then finish")
      (expect (reviewnator-finish-review review) :to-equal worktree)
      (expect (current-kill 0) :to-match "\n### 1\\. `edited\\.txt` (whole file)\n\nFix it\\.")
      (expect (file-exists-p (plist-get review :git-dir)) :not :to-be-truthy)
      (expect (reviewnator-git-reviews clone) :to-equal nil)
      (expect (reviewnator-finish-test--refs clone 1) :to-equal nil))))

(provide 'reviewnator-finish-test)
;;; reviewnator-finish-test.el ends here
