;;; reviewnator-carry-notes-test.el --- Notes carried across a refresh -*- lexical-binding: t; -*-

;;; Commentary:

;; Git tests of the review notes that a refresh, a completed interrupted
;; refresh and a restart carry to the new reviewed commit, and that undo
;; puts back.  They run against the fixture of `reviewnator-fixture' and are
;; skipped below git 2.43.

;;; Code:

(require 'buttercup)
(require 'seq)
(require 'reviewnator-git)
(require 'reviewnator-notes)
(require 'reviewnator-fixture
         (expand-file-name "reviewnator-fixture"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defun reviewnator-carry-notes-test--facts (fixture)
  "Return the pull request facts of FIXTURE that a refresh reads."
  (list :title "The fixture pull request" :author "Agent" :description "Changes."
        :state 'open :source (plist-get fixture :source)
        :destination (plist-get fixture :destination)))

(defun reviewnator-carry-notes-test--add (worktree &rest fields)
  "Add a note with FIELDS to the review of WORKTREE and return its id.
The note is an unsent stock-hunk note on the new side, written at the
reviewed commit, unless FIELDS say otherwise."
  (let ((note (list :origin 'stock-hunk :side 'new :status 'modified
                    :instruction "Look." :code "code" :created "2026-12-17T10:00:00+0000"
                    :commit (reviewnator-fixture-git worktree "rev-parse"
                                                     "refs/reviewnator/1/tip"))))
    (while fields
      (setq note (plist-put note (pop fields) (pop fields))))
    (plist-get (reviewnator-notes-add (reviewnator-git-dir worktree) note) :id)))

(defun reviewnator-carry-notes-test--note (worktree id)
  "Return the note ID of the review of WORKTREE."
  (reviewnator-notes-get (reviewnator-git-dir worktree) id))

(defun reviewnator-carry-notes-test--place (worktree id)
  "Return (FILE LINES COMMIT) of the note ID of the review of WORKTREE."
  (let ((note (reviewnator-carry-notes-test--note worktree id)))
    (list (plist-get note :file) (plist-get note :lines) (plist-get note :commit))))

(defun reviewnator-carry-notes-test--commit (fixture message change)
  "Let the agent of FIXTURE commit CHANGE on the pull request and push it.
CHANGE is called with the agent's directory.  Return the new tip."
  (let ((agent (plist-get fixture :agent)))
    (funcall change agent)
    (reviewnator-fixture-git agent "add" "-A")
    (reviewnator-fixture-git agent "commit" "-q" "-m" message)
    (reviewnator-fixture-git agent "push" "-q" "origin" reviewnator-fixture-source)
    (reviewnator-fixture-git agent "rev-parse" "HEAD")))

(defun reviewnator-carry-notes-test--insert-lines (file after count)
  "Insert COUNT new lines into FILE after its line AFTER."
  (let ((lines (split-string (with-temp-buffer (insert-file-contents file) (buffer-string))
                             "\n")))
    (with-temp-file file
      (insert (string-join (append (seq-take lines after)
                                   (mapcar (lambda (i) (format "inserted %d" i))
                                           (number-sequence 1 count))
                                   (nthcdr after lines))
                           "\n")))))

(defun reviewnator-carry-notes-test--push-added-hunk (fixture)
  "Push 3 lines added after line 10 of edited.txt to FIXTURE's pull request.
Return the new tip."
  (reviewnator-carry-notes-test--commit
   fixture "pr: adds three lines"
   (lambda (agent)
     (reviewnator-carry-notes-test--insert-lines (expand-file-name "edited.txt" agent) 10 3))))

(describe "Notes carried across a refresh"
  :var (fixture clone worktree)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (reviewnator-fixture-create)
          clone (plist-get fixture :clone))
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-fixture-open-reviewed fixture))))
  (after-each
    (when fixture (reviewnator-fixture-delete fixture)))

  (it "moves an unsent note below an added hunk down by the hunk's size"
    (reviewnator-fixture-with-environment
      (let ((above (reviewnator-carry-notes-test--add worktree :file "edited.txt"
                                                    :lines '(5 . 5)))
            (below (reviewnator-carry-notes-test--add worktree :file "edited.txt"
                                                    :lines '(20 . 22)))
            (t2 (reviewnator-carry-notes-test--push-added-hunk fixture)))
        (reviewnator-git-refresh worktree (reviewnator-carry-notes-test--facts fixture))
        (expect (reviewnator-carry-notes-test--place worktree above)
                :to-equal (list "edited.txt" '(5 . 5) t2))
        (expect (reviewnator-carry-notes-test--place worktree below)
                :to-equal (list "edited.txt" '(23 . 25) t2)))))

  (it "moves an old-side note when the merge-base moved"
    (reviewnator-fixture-with-environment
      (let* ((note (reviewnator-carry-notes-test--add worktree :side 'old :file "other.txt"
                                                    :lines '(30 . 31)))
             (agent (plist-get fixture :agent)))
        (reviewnator-fixture-git agent "checkout" "-q" "main")
        (reviewnator-carry-notes-test--insert-lines (expand-file-name "other.txt" agent) 5 2)
        (reviewnator-fixture-git agent "commit" "-q" "-am" "main: two lines more")
        (reviewnator-fixture-git agent "push" "-q" "origin" "main")
        (reviewnator-fixture-git agent "checkout" "-q" reviewnator-fixture-source)
        (reviewnator-fixture-git agent "rebase" "-q" "main")
        (reviewnator-fixture-git agent "push" "-q" "--force" "origin" reviewnator-fixture-source)
        (reviewnator-git-refresh worktree (reviewnator-carry-notes-test--facts fixture))
        (expect (reviewnator-carry-notes-test--place worktree note)
                :to-equal (list "other.txt" '(32 . 33)
                                (reviewnator-fixture-git agent "rev-parse" "HEAD"))))))

  (it "keeps the lines of an old-side note when the merge-base did not move"
    (reviewnator-fixture-with-environment
      (let ((note (reviewnator-carry-notes-test--add worktree :side 'old :file "edited.txt"
                                                   :lines '(20 . 22)))
            (t2 (reviewnator-carry-notes-test--push-added-hunk fixture)))
        (reviewnator-git-refresh worktree (reviewnator-carry-notes-test--facts fixture))
        (expect (reviewnator-carry-notes-test--place worktree note)
                :to-equal (list "edited.txt" '(20 . 22) t2)))))

  (it "follows a rename, and moves only the path of a whole-file note"
    (reviewnator-fixture-with-environment
      (let* ((lines (reviewnator-carry-notes-test--add worktree :file "other.txt"
                                                     :lines '(25 . 26)))
             (whole (reviewnator-carry-notes-test--add worktree :origin 'file :status 'new
                                                     :file "new-file.txt" :lines nil))
             (t2 (reviewnator-carry-notes-test--commit
                  fixture "pr: renames two files"
                  (lambda (agent)
                    (reviewnator-fixture-git agent "mv" "other.txt" "other-renamed.txt")
                    (reviewnator-fixture-git agent "mv" "new-file.txt" "brand-new.txt")))))
        (reviewnator-git-refresh worktree (reviewnator-carry-notes-test--facts fixture))
        (expect (reviewnator-carry-notes-test--place worktree lines)
                :to-equal (list "other-renamed.txt" '(25 . 26) t2))
        (expect (reviewnator-carry-notes-test--place worktree whole)
                :to-equal (list "brand-new.txt" nil t2)))))

  (it "leaves sent notes, General notes and Description notes alone"
    (reviewnator-fixture-with-environment
      (let* ((git-dir (reviewnator-git-dir worktree))
             (ids (list (reviewnator-carry-notes-test--add
                         worktree :file "edited.txt" :lines '(20 . 22)
                         :sent '(:batch 1 :target copied :time "2026-12-17T10:00:00+0000"))
                        (reviewnator-carry-notes-test--add
                         worktree :origin 'general :side nil :status nil)
                        (reviewnator-carry-notes-test--add
                         worktree :origin 'description :side nil :status nil
                         :quote "Changes.")))
             (before (mapcar (lambda (id) (reviewnator-notes-get git-dir id)) ids)))
        (reviewnator-carry-notes-test--push-added-hunk fixture)
        (reviewnator-git-refresh worktree (reviewnator-carry-notes-test--facts fixture))
        (expect (mapcar (lambda (id) (reviewnator-notes-get git-dir id)) ids)
                :to-equal before))))

  (it "is undone with the refresh, leaving notes written after it"
    (reviewnator-fixture-with-environment
      (let* ((git-dir (reviewnator-git-dir worktree))
             (t1 (reviewnator-fixture-git worktree "rev-parse" "refs/reviewnator/1/tip"))
             (moved (reviewnator-carry-notes-test--add worktree :file "edited.txt"
                                                     :lines '(20 . 22)))
             (gone (reviewnator-carry-notes-test--add worktree :file "edited.txt"
                                                    :lines '(40 . 40)))
             (t2 (reviewnator-carry-notes-test--push-added-hunk fixture)))
        (reviewnator-git-refresh worktree (reviewnator-carry-notes-test--facts fixture))
        (expect (reviewnator-carry-notes-test--place worktree moved)
                :to-equal (list "edited.txt" '(23 . 25) t2))
        ;; Ticket 39 marks a note outdated; undo takes that back too.
        (reviewnator-notes-replace git-dir (plist-put (reviewnator-notes-get git-dir moved)
                                                    :outdated t))
        (reviewnator-notes-delete git-dir gone)
        (let* ((later (reviewnator-carry-notes-test--add worktree :file "edited.txt"
                                                       :lines '(30 . 30)))
               (written (reviewnator-notes-get git-dir later)))
          (reviewnator-git-undo-refresh worktree)
          (expect (reviewnator-carry-notes-test--place worktree moved)
                  :to-equal (list "edited.txt" '(20 . 22) t1))
          (expect (plist-member (reviewnator-notes-get git-dir moved) :outdated)
                  :not :to-be-truthy)
          (expect (reviewnator-notes-get git-dir gone) :to-equal nil)
          (expect (reviewnator-notes-get git-dir later) :to-equal written))
        (expect (plist-member (reviewnator-git-read-state (reviewnator-git-state-file worktree))
                              :previous-note-places)
                :not :to-be-truthy))))

  (it "moves notes once when an interrupted refresh is completed, and undoes it"
    (reviewnator-fixture-with-environment
      (let* ((t1 (reviewnator-fixture-git worktree "rev-parse" "refs/reviewnator/1/tip"))
             (note (reviewnator-carry-notes-test--add worktree :file "edited.txt"
                                                    :lines '(20 . 22)))
             (t2 (reviewnator-carry-notes-test--push-added-hunk fixture))
             ;; A note already carried before the refresh was cut off.
             (carried (reviewnator-carry-notes-test--add worktree :file "edited.txt"
                                                       :lines '(23 . 25) :commit t2))
             (hook (expand-file-name ".git/hooks/post-checkout" clone)))
        ;; git restore runs post-checkout; a failing hook stops step 5.
        (make-directory (file-name-directory hook) t)
        (with-temp-file hook (insert "#!/bin/sh\nexit 1\n"))
        (set-file-modes hook #o755)
        (expect (reviewnator-git-refresh worktree (reviewnator-carry-notes-test--facts fixture))
                :to-throw 'reviewnator-git-error)
        (delete-file hook)
        (expect (reviewnator-carry-notes-test--place worktree note)
                :to-equal (list "edited.txt" '(20 . 22) t1))
        (reviewnator-git-refresh-apply worktree)
        (expect (reviewnator-carry-notes-test--place worktree note)
                :to-equal (list "edited.txt" '(23 . 25) t2))
        (expect (reviewnator-carry-notes-test--place worktree carried)
                :to-equal (list "edited.txt" '(23 . 25) t2))
        (reviewnator-git-undo-refresh worktree)
        (expect (reviewnator-carry-notes-test--place worktree note)
                :to-equal (list "edited.txt" '(20 . 22) t1)))))

  (it "marks a note on changed lines outdated, keeps its place, and counts it"
    (reviewnator-fixture-with-environment
      (let* ((t1 (reviewnator-fixture-git worktree "rev-parse" "refs/reviewnator/1/tip"))
             (note (reviewnator-carry-notes-test--add worktree :file "edited.txt"
                                                    :lines '(10 . 12)))
             (moved (reviewnator-carry-notes-test--add worktree :file "edited.txt"
                                                     :lines '(20 . 22)))
             (t2 (reviewnator-carry-notes-test--commit
                  fixture "pr: changes line 11 and adds a line after 2"
                  (lambda (agent)
                    (let ((file (expand-file-name "edited.txt" agent)))
                      (reviewnator-fixture-change-line file "edited" 11 "CHANGED IN V2")
                      (reviewnator-carry-notes-test--insert-lines file 2 1)))))
             (result (reviewnator-git-refresh worktree
                                            (reviewnator-carry-notes-test--facts fixture))))
        (expect (plist-get result :report) :to-match "; 1 note outdated\\'")
        (expect (plist-get (plist-get (reviewnator-git-read-state
                                       (reviewnator-git-state-file worktree))
                                      :last-refresh)
                           :report)
                :to-equal (plist-get result :report))
        (expect (reviewnator-carry-notes-test--place worktree note)
                :to-equal (list "edited.txt" '(10 . 12) t1))
        (expect (plist-get (reviewnator-carry-notes-test--note worktree note) :outdated)
                :to-be t)
        (expect (reviewnator-carry-notes-test--place worktree moved)
                :to-equal (list "edited.txt" '(21 . 23) t2))
        (expect (plist-get (reviewnator-carry-notes-test--note worktree moved) :outdated)
                :to-be nil)
        ;; A later refresh does not remap it, and counts no outdated note.
        (let* ((outdated (reviewnator-carry-notes-test--note worktree note))
               (t3 (reviewnator-carry-notes-test--push-added-hunk fixture))
               (later (reviewnator-git-refresh worktree
                                             (reviewnator-carry-notes-test--facts fixture))))
          (expect (plist-get later :report) :not :to-match "outdated")
          (expect (reviewnator-carry-notes-test--note worktree note) :to-equal outdated)
          (expect (reviewnator-carry-notes-test--place worktree moved)
                  :to-equal (list "edited.txt" '(24 . 26) t3))
          ;; Undo of that refresh leaves the outdated note as it is.
          (reviewnator-git-undo-refresh worktree)
          (expect (reviewnator-carry-notes-test--note worktree note) :to-equal outdated)
          (expect (reviewnator-carry-notes-test--place worktree moved)
                  :to-equal (list "edited.txt" '(21 . 23) t2))))))

  (it "marks a note outdated when its file is deleted from the pull request"
    (reviewnator-fixture-with-environment
      (let* ((t1 (reviewnator-fixture-git worktree "rev-parse" "refs/reviewnator/1/tip"))
             (note (reviewnator-carry-notes-test--add worktree :file "new-file.txt"
                                                    :status 'new :lines '(3 . 4)))
             (whole (reviewnator-carry-notes-test--add worktree :origin 'file :status 'new
                                                     :file "new-file.txt" :lines nil)))
        (reviewnator-carry-notes-test--commit
         fixture "pr: drops new-file.txt"
         (lambda (agent) (reviewnator-fixture-git agent "rm" "-q" "new-file.txt")))
        (expect (plist-get (reviewnator-git-refresh worktree
                                                  (reviewnator-carry-notes-test--facts fixture))
                           :report)
                :to-match "; 2 notes outdated\\'")
        (expect (reviewnator-carry-notes-test--place worktree note)
                :to-equal (list "new-file.txt" '(3 . 4) t1))
        (expect (reviewnator-carry-notes-test--place worktree whole)
                :to-equal (list "new-file.txt" nil t1))
        (expect (mapcar (lambda (id)
                          (plist-get (reviewnator-carry-notes-test--note worktree id) :outdated))
                        (list note whole))
                :to-equal '(t t)))))

  (it "carries a reopened sent note to the reviewed commit, outdated or not"
    (reviewnator-fixture-with-environment
      (let* ((git-dir (reviewnator-git-dir worktree))
             (t1 (reviewnator-fixture-git worktree "rev-parse" "refs/reviewnator/1/tip"))
             (sent '(:batch 1 :number 1 :target copied :time "2026-12-17T10:00:00+0000"))
             (moved (reviewnator-carry-notes-test--add worktree :file "edited.txt"
                                                     :lines '(20 . 22) :sent sent))
             (changed (reviewnator-carry-notes-test--add worktree :file "edited.txt"
                                                       :lines '(10 . 12) :sent sent))
             (t2 (reviewnator-carry-notes-test--commit
                  fixture "pr: changes line 11 and adds a line after 2"
                  (lambda (agent)
                    (let ((file (expand-file-name "edited.txt" agent)))
                      (reviewnator-fixture-change-line file "edited" 11 "CHANGED IN V2")
                      (reviewnator-carry-notes-test--insert-lines file 2 1))))))
        (reviewnator-git-refresh worktree (reviewnator-carry-notes-test--facts fixture))
        (expect (reviewnator-carry-notes-test--place worktree moved)
                :to-equal (list "edited.txt" '(20 . 22) t1))
        (reviewnator-notes-reopen git-dir moved)
        (reviewnator-notes-reopen git-dir changed)
        (expect (reviewnator-carry-notes-test--place worktree moved)
                :to-equal (list "edited.txt" '(21 . 23) t2))
        (expect (plist-get (reviewnator-carry-notes-test--note worktree moved) :outdated)
                :to-be nil)
        (expect (reviewnator-carry-notes-test--place worktree changed)
                :to-equal (list "edited.txt" '(10 . 12) t1))
        (expect (plist-get (reviewnator-carry-notes-test--note worktree changed) :outdated)
                :to-be t)
        (expect (seq-filter (lambda (id)
                              (plist-get (reviewnator-carry-notes-test--note worktree id) :sent))
                            (list moved changed))
                :to-equal nil))))

  (it "carries notes at a restart"
    (reviewnator-fixture-with-environment
      (let ((note (reviewnator-carry-notes-test--add worktree :file "edited.txt"
                                                   :lines '(20 . 22)))
            (t2 (reviewnator-carry-notes-test--push-added-hunk fixture)))
        (reviewnator-git-restart worktree (reviewnator-carry-notes-test--facts fixture))
        (expect (reviewnator-carry-notes-test--place worktree note)
                :to-equal (list "edited.txt" '(23 . 25) t2))))))

(provide 'reviewnator-carry-notes-test)
;;; reviewnator-carry-notes-test.el ends here
