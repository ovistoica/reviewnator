;;; reviewnator-source-notes-test.el --- Tests of source notes -*- lexical-binding: t; -*-

;;; Commentary:

;; Ticket 29: `C-c r n' in a source buffer of a review worktree, and the
;; option `reviewnator-show-notes-under-code', which highlights the lines of
;; each unsent note and shows its instruction under them, in source files
;; and in stock hunks of the review status buffer.  The pure parts are in
;; `reviewnator-notes-test.el'.  These run against the git fixture and are
;; skipped below git 2.43.

;;; Code:

(require 'buttercup)
(require 'reviewnator)
(require 'reviewnator-status-fixture
         (expand-file-name "reviewnator-status-fixture"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defun reviewnator-source-notes-test--visit (worktree file &optional line)
  "Visit FILE of WORKTREE, make its buffer current, and go to LINE."
  (set-buffer (find-file-noselect (expand-file-name file worktree)))
  (goto-char (point-min))
  (when line
    (forward-line (1- line))))

(defun reviewnator-source-notes-test--compose (instruction)
  "Type INSTRUCTION in the note compose buffer and save it with C-c C-c."
  (with-current-buffer reviewnator-notes-compose-buffer-name
    (goto-char (point-max))
    (insert instruction)
    (reviewnator-status-fixture-press "C-c C-c")))

(defun reviewnator-source-notes-test--compose-header ()
  "Return the header text of the note compose buffer."
  (with-current-buffer reviewnator-notes-compose-buffer-name
    (buffer-substring-no-properties (point-min) reviewnator-notes--compose-start)))

(defun reviewnator-source-notes-test--notes (worktree)
  "Return the stored notes of the review WORKTREE."
  (plist-get (reviewnator-notes-read (reviewnator-git-dir worktree)) :notes))

(defun reviewnator-source-notes-test--highlights (&optional start end)
  "Return the note highlights of the current buffer between START and END.
Each is (ID FIRST-TEXT LAST-TEXT INSTRUCTION): the note id, the text of
the first and of the last highlighted line, and the text shown under
them, without properties.  Sorted by id."
  (let (found)
    (dolist (overlay (overlays-in (or start (point-min)) (or end (point-max))))
      (when (and (overlay-get overlay 'reviewnator-note)
                 (eq (overlay-get overlay 'face) 'reviewnator-note-lines))
        (let ((text (seq-find (lambda (other)
                                (and (eql (overlay-get other 'reviewnator-note)
                                          (overlay-get overlay 'reviewnator-note))
                                     (overlay-get other 'after-string)))
                              (overlays-in (overlay-end overlay) (overlay-end overlay)))))
          (push (list (overlay-get overlay 'reviewnator-note)
                      (save-excursion
                        (goto-char (overlay-start overlay))
                        (buffer-substring-no-properties (line-beginning-position)
                                                        (line-end-position)))
                      (save-excursion
                        (goto-char (overlay-end overlay))
                        (buffer-substring-no-properties (line-beginning-position)
                                                        (line-end-position)))
                      (and text (substring-no-properties (overlay-get text 'after-string))))
                found))))
    (seq-sort-by #'car #'< found)))

(defun reviewnator-source-notes-test--note (id file lines &rest fields)
  "Return an unsent note ID on LINES of FILE, with FIELDS added."
  (let ((note (list :id id :origin 'source-line :side 'new :file file :old-file nil
                    :status 'modified :lines lines :code "x\n" :diff nil
                    :instruction (format "Note %d." id))))
    (while fields
      (setq note (plist-put note (pop fields) (pop fields))))
    note))

(describe "Review notes from a source file"
  :var (fixture worktree)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (reviewnator-fixture-create))
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-status-fixture-open fixture))))
  (after-each
    (when (get-buffer reviewnator-notes-compose-buffer-name)
      (kill-buffer reviewnator-notes-compose-buffer-name))
    (reviewnator-status-fixture-kill-buffers)
    (when fixture (reviewnator-fixture-delete fixture)))

  (it "writes a note on the current line, with the file's status in the diff"
    (reviewnator-fixture-with-environment
      (reviewnator-source-notes-test--visit worktree "renamed-new.txt" 15)
      (call-interactively #'reviewnator-note-new)
      (expect (reviewnator-source-notes-test--compose-header)
              :to-match "\\`Note on renamed-new\\.txt:15\n.*renamed line 15 CHANGED BY PR\n")
      (reviewnator-source-notes-test--compose "Why this change?")
      (let ((note (car (reviewnator-source-notes-test--notes worktree))))
        (expect (seq-take note 14)
                :to-equal '(:id 1 :origin source-line :side new :file "renamed-new.txt"
                                :old-file "renamed-old.txt" :status renamed
                                :lines (15 . 15)))
        (expect (plist-get note :code) :to-equal "renamed line 15 CHANGED BY PR\n")
        (expect (plist-get note :diff) :to-be nil)
        (expect (plist-get note :commit)
                :to-equal (reviewnator-fixture-git (plist-get fixture :agent) "rev-parse"
                                                 (plist-get fixture :source))))))

  (it "writes a note on the lines of the region"
    (reviewnator-fixture-with-environment
      (reviewnator-source-notes-test--visit worktree "new-file.txt" 2)
      (transient-mark-mode 1)
      (set-mark (point))
      (forward-line 2)
      (activate-mark)
      (call-interactively #'reviewnator-note-new)
      (expect mark-active :not :to-be-truthy)
      (reviewnator-source-notes-test--compose "Two lines.")
      (let ((note (car (reviewnator-source-notes-test--notes worktree))))
        (expect (seq-take note 14)
                :to-equal '(:id 1 :origin source-region :side new :file "new-file.txt"
                                :old-file nil :status new :lines (2 . 3)))
        (expect (plist-get note :code) :to-equal "new line 2\nnew line 3\n"))))

  (it "gives a file that the pull request leaves alone the status modified"
    (reviewnator-fixture-with-environment
      (reviewnator-source-notes-test--visit worktree "main-touch.txt" 3)
      (call-interactively #'reviewnator-note-new)
      (reviewnator-source-notes-test--compose "Unchanged.")
      (expect (seq-take (car (reviewnator-source-notes-test--notes worktree)) 14)
              :to-equal '(:id 1 :origin source-line :side new :file "main-touch.txt"
                              :old-file nil :status modified :lines (3 . 3)))))

  (it "writes a General note with the menu's N, which RET then visits in the status buffer"
    (reviewnator-fixture-with-environment
      (reviewnator-source-notes-test--visit worktree "edited.txt" 3)
      (transient-mark-mode 1)
      (set-mark (point))
      (forward-line 2)
      (activate-mark)
      (let ((source (current-buffer)))
        (call-interactively (plist-get (cdr (transient-get-suffix 'reviewnator-menu "N"))
                                       :command))
        (expect (buffer-local-value 'mark-active source) :to-be-truthy))
      (expect (reviewnator-source-notes-test--compose-header)
              :to-equal "Note on Pull request\n\nInstruction for the agent:\n")
      (reviewnator-source-notes-test--compose "Rename the title.")
      (expect (seq-take (car (reviewnator-source-notes-test--notes worktree)) 8)
              :to-equal '(:id 1 :origin general :code nil :diff nil))
      ;; From the source file, visiting the note shows the review status buffer.
      (reviewnator-source-notes-test--visit worktree "edited.txt" 3)
      (spy-on 'completing-read :and-return-value "1  Pull request  Rename the title.")
      (call-interactively #'reviewnator-note-visit)
      (expect (derived-mode-p 'magit-status-mode) :to-be-truthy)
      (expect (point) :to-equal (point-min)))))

(describe "Review notes under the code"
  :var (fixture worktree git-dir)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (reviewnator-fixture-create))
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-status-fixture-open fixture))
      (setq git-dir (reviewnator-git-dir worktree))
      (reviewnator-notes-write
       git-dir
       (list :next-id 5
             :notes (list (reviewnator-source-notes-test--note 1 "edited.txt" '(5 . 6))
                          (reviewnator-source-notes-test--note 2 "edited.txt" '(10 . 10)
                                                             :sent '(:batch 1 :number 1))
                          (reviewnator-source-notes-test--note 3 "edited.txt" '(20 . 20)
                                                             :side 'old)
                          (reviewnator-source-notes-test--note 4 "other.txt" '(1 . 1)))))))
  (after-each
    (customize-set-variable 'reviewnator-show-notes-under-code nil)
    (when (get-buffer reviewnator-notes-compose-buffer-name)
      (kill-buffer reviewnator-notes-compose-buffer-name))
    (reviewnator-status-fixture-kill-buffers)
    (when fixture (reviewnator-fixture-delete fixture)))

  (it "is off by default"
    (expect (default-value 'reviewnator-show-notes-under-code) :to-be nil)
    (expect (custom-variable-p 'reviewnator-show-notes-under-code) :to-be-truthy)
    (reviewnator-fixture-with-environment
      (reviewnator-source-notes-test--visit worktree "edited.txt")
      (expect (reviewnator-source-notes-test--highlights) :to-equal nil)))

  (it "highlights the lines of each unsent new-side note of a source file"
    (reviewnator-fixture-with-environment
      (customize-set-variable 'reviewnator-show-notes-under-code t)
      (reviewnator-source-notes-test--visit worktree "edited.txt")
      (expect (reviewnator-source-notes-test--highlights)
              :to-equal '((1 "edited line 5 CHANGED BY PR" "edited line 6" "\n  ✎ Note 1.")))))

  (it "turns the highlights on and off in open buffers with the option"
    (reviewnator-fixture-with-environment
      (reviewnator-source-notes-test--visit worktree "edited.txt")
      (customize-set-variable 'reviewnator-show-notes-under-code t)
      (expect (mapcar #'car (reviewnator-source-notes-test--highlights)) :to-equal '(1))
      (customize-set-variable 'reviewnator-show-notes-under-code nil)
      (expect (reviewnator-source-notes-test--highlights) :to-equal nil)))

  (it "follows a new, edited, deleted, sent or reopened note"
    (reviewnator-fixture-with-environment
      (customize-set-variable 'reviewnator-show-notes-under-code t)
      (reviewnator-source-notes-test--visit worktree "edited.txt" 30)
      ;; New.
      (call-interactively #'reviewnator-note-new)
      (reviewnator-source-notes-test--compose "Line 30.")
      (reviewnator-source-notes-test--visit worktree "edited.txt")
      (expect (mapcar #'car (reviewnator-source-notes-test--highlights)) :to-equal '(1 5))
      ;; Edited, from the note under point.
      (reviewnator-source-notes-test--visit worktree "edited.txt" 30)
      (call-interactively #'reviewnator-note-edit)
      (with-current-buffer reviewnator-notes-compose-buffer-name
        (delete-region reviewnator-notes--compose-start (point-max)))
      (reviewnator-source-notes-test--compose "Line 30, edited.\nSecond line.")
      (reviewnator-source-notes-test--visit worktree "edited.txt")
      (expect (nth 3 (cadr (reviewnator-source-notes-test--highlights)))
              :to-equal "\n  ✎ Line 30, edited.\n    Second line.")
      ;; Sent, then reopened.
      (reviewnator-notes-mark-sent git-dir '(5) 'copied "copied")
      (expect (mapcar #'car (reviewnator-source-notes-test--highlights)) :to-equal '(1))
      (reviewnator-notes-update
       git-dir
       (lambda (notes)
         (plist-put (copy-sequence notes) :notes
                    (mapcar (lambda (note)
                              (let ((reopened (copy-sequence note)))
                                (cl-remf reopened :sent)
                                reopened))
                            (plist-get notes :notes)))))
      (expect (mapcar #'car (reviewnator-source-notes-test--highlights)) :to-equal '(1 2 5))
      ;; Deleted, from the note under point.
      (spy-on 'y-or-n-p :and-return-value t)
      (reviewnator-source-notes-test--visit worktree "edited.txt" 6)
      (call-interactively #'reviewnator-note-delete)
      (expect (mapcar (lambda (note) (plist-get note :id))
                      (reviewnator-source-notes-test--notes worktree))
              :to-equal '(2 3 4 5))
      (expect (mapcar #'car (reviewnator-source-notes-test--highlights)) :to-equal '(2 5))))

  (it "shows no sent note, and shows it again once reopened or edited"
    (reviewnator-fixture-with-environment
      (customize-set-variable 'reviewnator-show-notes-under-code t)
      (let ((source (progn (reviewnator-source-notes-test--visit worktree "edited.txt")
                           (current-buffer))))
        ;; Note 2 is sent.
        (expect (mapcar #'car (reviewnator-source-notes-test--highlights)) :to-equal '(1))
        ;; C-c r r from the source file, choosing the sent note.
        (spy-on 'completing-read :and-call-fake
                (lambda (_prompt choices &rest _)
                  (seq-find (lambda (choice) (string-prefix-p "2 " choice))
                            (mapcar #'car choices))))
        (call-interactively #'reviewnator-note-reopen)
        (expect (plist-get (reviewnator-notes-get git-dir 2) :sent) :not :to-be-truthy)
        (with-current-buffer source
          (expect (mapcar #'car (reviewnator-source-notes-test--highlights)) :to-equal '(1 2)))
        ;; Sent again: its highlight goes.
        (reviewnator-notes-mark-sent git-dir '(2) 'copied "copied")
        (with-current-buffer source
          (expect (mapcar #'car (reviewnator-source-notes-test--highlights)) :to-equal '(1)))
        ;; e on the sent note in the status buffer reopens it with the new text.
        (with-current-buffer (reviewnator-status-fixture-show worktree)
          (reviewnator-status-fixture-goto
           (car (oref (car (oref (reviewnator-status-fixture-section 'reviewnator-sent-notes)
                                 children))
                      children)))
          (reviewnator-status-fixture-press "e"))
        (with-current-buffer reviewnator-notes-compose-buffer-name
          (delete-region reviewnator-notes--compose-start (point-max)))
        (reviewnator-source-notes-test--compose "Still not fixed.")
        (with-current-buffer source
          (expect (cadr (reviewnator-source-notes-test--highlights))
                  :to-equal '(2 "edited line 10" "edited line 10"
                                "\n  ✎ Still not fixed."))))))

  (it "asks which note when several are under point"
    (reviewnator-fixture-with-environment
      (customize-set-variable 'reviewnator-show-notes-under-code t)
      (reviewnator-notes-add git-dir (seq-drop (reviewnator-source-notes-test--note
                                              0 "edited.txt" '(6 . 7))
                                             2))
      (reviewnator-source-notes-test--visit worktree "edited.txt" 6)
      (spy-on 'completing-read :and-call-fake
              (lambda (_prompt choices &rest _)
                (seq-find (lambda (choice) (string-prefix-p "5 " choice))
                          (mapcar #'car choices))))
      (spy-on 'y-or-n-p :and-return-value t)
      (call-interactively #'reviewnator-note-delete)
      (expect 'completing-read :to-have-been-called)
      (expect (mapcar (lambda (note) (plist-get note :id))
                      (reviewnator-source-notes-test--notes worktree))
              :to-equal '(1 2 3 4))))

  (it "keeps the highlights after a revert"
    (reviewnator-fixture-with-environment
      (customize-set-variable 'reviewnator-show-notes-under-code t)
      (reviewnator-source-notes-test--visit worktree "edited.txt")
      (revert-buffer t t t)
      (expect (mapcar #'car (reviewnator-source-notes-test--highlights)) :to-equal '(1))))

  (it "highlights unsent notes in stock hunks of the status buffer, in both sections"
    (reviewnator-fixture-with-environment
      (customize-set-variable 'reviewnator-show-notes-under-code t)
      (reviewnator-status-fixture-show worktree)
      (let ((hunk (car (reviewnator-status-fixture-hunks 'unstaged "edited.txt"))))
        (expect (reviewnator-source-notes-test--highlights (oref hunk start) (oref hunk end))
                :to-equal '((1 "+edited line 5 CHANGED BY PR" " edited line 6"
                               "\n  ✎ Note 1."))))
      (let ((hunk (cadr (reviewnator-status-fixture-hunks 'unstaged "edited.txt"))))
        ;; The old-side note 3 is on line 20 of HEAD, outside this hunk.
        (expect (reviewnator-source-notes-test--highlights (oref hunk start) (oref hunk end))
                :to-equal nil))
      (reviewnator-status-fixture-goto
       (car (reviewnator-status-fixture-hunks 'unstaged "edited.txt")))
      (reviewnator-status-fixture-press "s")
      (let ((hunk (car (reviewnator-status-fixture-hunks 'staged "edited.txt"))))
        (expect (reviewnator-source-notes-test--highlights (oref hunk start) (oref hunk end))
                :to-equal '((1 "+edited line 5 CHANGED BY PR" " edited line 6"
                               "\n  ✎ Note 1."))))
      ;; A sent mark, from another buffer, takes the highlight away.
      (with-temp-buffer
        (reviewnator-notes-mark-sent git-dir '(1) 'copied "copied"))
      (expect (reviewnator-source-notes-test--highlights) :to-equal nil))))

(describe "Outdated notes"
  :var (fixture worktree git-dir)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (reviewnator-fixture-create))
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-status-fixture-open fixture))
      (setq git-dir (reviewnator-git-dir worktree))
      (reviewnator-notes-write
       git-dir
       (list :next-id 3
             :notes (list (reviewnator-source-notes-test--note 1 "edited.txt" '(5 . 6)
                                                             :outdated t :commit "0ld")
                          (reviewnator-source-notes-test--note 2 "edited.txt" '(10 . 10)))))))
  (after-each
    (customize-set-variable 'reviewnator-show-notes-under-code nil)
    (when (get-buffer reviewnator-notes-compose-buffer-name)
      (kill-buffer reviewnator-notes-compose-buffer-name))
    (reviewnator-status-fixture-kill-buffers)
    (when fixture (reviewnator-fixture-delete fixture)))

  (it "are marked in Review notes and have no highlight under the code"
    (reviewnator-fixture-with-environment
      (customize-set-variable 'reviewnator-show-notes-under-code t)
      (with-current-buffer (reviewnator-status-fixture-show worktree)
        (expect (mapcar (lambda (section)
                          (string-trim (buffer-substring-no-properties (oref section start)
                                                                       (oref section content))))
                        (oref (reviewnator-status-fixture-section 'reviewnator-notes) children))
                :to-equal '("edited.txt:5-6 (outdated)  Note 1."
                            "edited.txt:10  Note 2."))
        (expect (mapcar #'car (reviewnator-source-notes-test--highlights)) :to-equal nil))
      (reviewnator-source-notes-test--visit worktree "edited.txt")
      (expect (mapcar #'car (reviewnator-source-notes-test--highlights)) :to-equal '(2))))

  (it "is placed again at point when e is answered yes from a source line"
    (reviewnator-fixture-with-environment
      (reviewnator-source-notes-test--visit worktree "edited.txt" 30)
      (spy-on 'completing-read :and-call-fake
              (lambda (_prompt choices &rest _)
                (seq-find (lambda (choice) (string-prefix-p "1 " choice))
                          (mapcar #'car choices))))
      (spy-on 'y-or-n-p :and-return-value t)
      (call-interactively #'reviewnator-note-edit)
      (expect 'y-or-n-p :to-have-been-called-with "Place note again at point? ")
      (expect (reviewnator-source-notes-test--compose-header)
              :to-match "\\`Note on edited\\.txt:30\n.*edited line 30 CHANGED BY PR\n")
      (reviewnator-source-notes-test--compose " Again.")
      (let ((note (reviewnator-notes-get git-dir 1)))
        (expect (plist-member note :outdated) :not :to-be-truthy)
        (expect (list (plist-get note :origin) (plist-get note :file) (plist-get note :lines)
                      (plist-get note :code) (plist-get note :instruction))
                :to-equal '(source-line "edited.txt" (30 . 30)
                                        "edited line 30 CHANGED BY PR\n" "Note 1. Again."))
        (expect (plist-get note :commit)
                :to-equal (reviewnator-fixture-git worktree "rev-parse"
                                                   "refs/reviewnator/1/tip")))))

  (it "stays outdated when e is answered no, or has no place at point"
    (reviewnator-fixture-with-environment
      (reviewnator-source-notes-test--visit worktree "edited.txt" 30)
      (spy-on 'completing-read :and-call-fake
              (lambda (_prompt choices &rest _)
                (seq-find (lambda (choice) (string-prefix-p "1 " choice))
                          (mapcar #'car choices))))
      (spy-on 'y-or-n-p :and-return-value nil)
      (call-interactively #'reviewnator-note-edit)
      (expect (reviewnator-source-notes-test--compose-header)
              :to-match "\\`Note on edited\\.txt:5-6\n")
      (reviewnator-source-notes-test--compose " Edited.")
      (expect (reviewnator-notes-get git-dir 1)
              :to-equal (reviewnator-source-notes-test--note
                         1 "edited.txt" '(5 . 6) :outdated t :commit "0ld"
                         :instruction "Note 1. Edited."))
      ;; From the note's own section in the status buffer: no question.
      (spy-calls-reset 'y-or-n-p)
      (with-current-buffer (reviewnator-status-fixture-show worktree)
        (reviewnator-status-fixture-goto
         (car (oref (reviewnator-status-fixture-section 'reviewnator-notes) children)))
        (reviewnator-status-fixture-press "e"))
      (expect 'y-or-n-p :not :to-have-been-called)
      (reviewnator-source-notes-test--compose " Twice.")
      (expect (plist-get (reviewnator-notes-get git-dir 1) :outdated) :to-be t))))

(provide 'reviewnator-source-notes-test)
;;; reviewnator-source-notes-test.el ends here
