;;; reviewnator-notes-sent-test.el --- Tests of sent notes and reopen -*- lexical-binding: t; -*-

;;; Commentary:

;; Pure tests of grouping sent notes into batches, and of reopening a
;; sent note, as a round trip through a temp git directory.

;;; Code:

(require 'buttercup)
(require 'reviewnator-notes)

(defun reviewnator-notes-sent-test-note (id &optional batch number target-title)
  "Return note ID, sent as NUMBER of BATCH to TARGET-TITLE when BATCH is non-nil."
  (append (list :id id :file "a.clj" :instruction "Fix." :commit "c1")
          (when batch
            (list :sent (list :batch batch :number number
                              :time (format "2026-12-16T14:3%d:00+01:00" batch)
                              :target 'copied :target-title target-title)))))

(describe "reviewnator-notes-sent-batches"
  (it "groups the sent notes by batch, newest batch first, notes in batch order"
    (let ((notes (list :next-id 7
                       :notes (list (reviewnator-notes-sent-test-note 1 1 2 "copied")
                                    (reviewnator-notes-sent-test-note 2)
                                    (reviewnator-notes-sent-test-note 3 2 1 "CHM-513 chat")
                                    (reviewnator-notes-sent-test-note 4 1 1 "copied")
                                    (reviewnator-notes-sent-test-note 5 1 3 "copied")
                                    (reviewnator-notes-sent-test-note 6)))))
      (expect (mapcar (lambda (batch)
                        (list (plist-get batch :batch) (plist-get batch :time)
                              (plist-get batch :target-title)
                              (mapcar (lambda (note) (plist-get note :id))
                                      (plist-get batch :notes))))
                      (reviewnator-notes-sent-batches notes))
              :to-equal '((2 "2026-12-16T14:32:00+01:00" "CHM-513 chat" (3))
                          (1 "2026-12-16T14:31:00+01:00" "copied" (4 1 5))))))

  (it "is empty while no note was sent"
    (expect (reviewnator-notes-sent-batches
             (list :next-id 3 :notes (list (reviewnator-notes-sent-test-note 1)
                                           (reviewnator-notes-sent-test-note 2))))
            :to-equal nil)))

(describe "reviewnator-notes-reopen"
  :var (git-dir)
  (before-each
    (setq git-dir (file-name-as-directory (make-temp-file "reviewnator-git-dir-" t)))
    (reviewnator-notes-write git-dir
                           (list :next-id 3
                                 :notes (list (reviewnator-notes-sent-test-note 1 1 1 "copied")
                                              (reviewnator-notes-sent-test-note 2 1 2 "copied")))))
  (after-each (delete-directory git-dir t))

  (it "drops the :sent mark and keeps the :commit, so the note is unsent again"
    (reviewnator-notes-reopen git-dir 2)
    (expect (reviewnator-notes-get git-dir 2)
            :to-equal '(:id 2 :file "a.clj" :instruction "Fix." :commit "c1"))
    (expect (mapcar (lambda (note) (plist-get note :id))
                    (reviewnator-notes-unsent (reviewnator-notes-read git-dir)))
            :to-equal '(2))
    (expect (plist-get (reviewnator-notes-get git-dir 1) :sent) :to-be-truthy)))

(provide 'reviewnator-notes-sent-test)
;;; reviewnator-notes-sent-test.el ends here
