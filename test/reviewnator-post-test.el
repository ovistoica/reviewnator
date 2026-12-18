;;; reviewnator-post-test.el --- Tests of posting in a peer review -*- lexical-binding: t; -*-

;;; Commentary:

;; In a peer review, `C-c r s' posts each unsent note as one comment on
;; the code host.  Pure tests of the note → comment mapping, the
;; Bitbucket request and the submit default; fake-host tests of the
;; posting run; one Bitbucket test with `spy-on' on the `bkt api'
;; function.

;;; Code:

(require 'buttercup)
(require 'reviewnator)
(require 'reviewnator-fake-host
         (expand-file-name "reviewnator-fake-host"
                           (file-name-directory (or load-file-name buffer-file-name))))
(require 'reviewnator-status-fixture
         (expand-file-name "reviewnator-status-fixture"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defun reviewnator-post-test--note (&rest fields)
  "Return a note on lines 3-5 of src/a.clj, new side, with FIELDS replaced."
  (let ((note (list :id 1 :origin 'stock-hunk :side 'new :file "src/a.clj" :old-file nil
                    :status 'modified :lines '(3 . 5) :code "(a)\n(b)\n(c)\n" :diff nil
                    :instruction "Use a constant.\n\n" :commit "0123456789abcdef0123")))
    (while fields
      (setq note (plist-put note (pop fields) (pop fields))))
    note))

(defconst reviewnator-post-test--hunks '((1 8 1 10) (40 7 42 6))
  "Hunks of a `-U3' diff: old lines 1-8 are new lines 1-10, old 40-46 new 42-47.")

(describe "reviewnator-notes-comment"
  (it "puts a note on new-side lines on those lines, with the instruction verbatim"
    (expect (reviewnator-notes-comment (reviewnator-post-test--note) t
                                     reviewnator-post-test--hunks)
            :to-equal '(:place (:file "src/a.clj" :side new :first 3 :last 5)
                        :body "Use a constant.")))

  (it "puts a note on old-side lines on the old side, a range included"
    (expect (reviewnator-notes-comment
             (reviewnator-post-test--note :side 'old :file "src/old.clj" :lines '(7 . 7)) t
             reviewnator-post-test--hunks)
            :to-equal '(:place (:file "src/old.clj" :side old :first 7 :last 7)
                        :body "Use a constant.")))

  (it "puts a note on new-side lines outside every hunk on the file, quoting the code"
    (expect (reviewnator-notes-comment
             (reviewnator-post-test--note :lines '(20 . 22)) t reviewnator-post-test--hunks)
            :to-equal
            (list :place '(:file "src/a.clj")
                  :body (concat "`src/a.clj` L20-22:\n"
                                "```clojure\n(a)\n(b)\n(c)\n```\n\nUse a constant."))))

  (it "puts a note on one old-side line outside every hunk on the file, quoting the code"
    (expect (reviewnator-notes-comment
             (reviewnator-post-test--note :side 'old :file "src/old.clj" :lines '(47 . 47)
                                        :code "(old)")
             t reviewnator-post-test--hunks)
            :to-equal
            (list :place '(:file "src/old.clj")
                  :body "`src/old.clj` L47:\n```clojure\n(old)\n```\n\nUse a constant.")))

  (it "counts a range half inside a hunk as outside, on either side"
    (expect (plist-get (reviewnator-notes-comment
                        (reviewnator-post-test--note :lines '(9 . 11)) t
                        reviewnator-post-test--hunks)
                       :place)
            :to-equal '(:file "src/a.clj"))
    (expect (plist-get (reviewnator-notes-comment
                        (reviewnator-post-test--note :side 'old :lines '(45 . 47)) t
                        reviewnator-post-test--hunks)
                       :place)
            :to-equal '(:file "src/a.clj")))

  (it "posts inline a range on the last lines of a hunk, on either side"
    (expect (plist-get (reviewnator-notes-comment
                        (reviewnator-post-test--note :lines '(42 . 47)) t
                        reviewnator-post-test--hunks)
                       :place)
            :to-equal '(:file "src/a.clj" :side new :first 42 :last 47))
    (expect (plist-get (reviewnator-notes-comment
                        (reviewnator-post-test--note :side 'old :lines '(40 . 46)) t
                        reviewnator-post-test--hunks)
                       :place)
            :to-equal '(:file "src/a.clj" :side old :first 40 :last 46)))

  (it "puts a note on lines of a file without hunks on the file"
    (expect (plist-get (reviewnator-notes-comment (reviewnator-post-test--note) t nil) :place)
            :to-equal '(:file "src/a.clj")))

  (it "puts a note on a whole file on the file"
    (expect (reviewnator-notes-comment
             (reviewnator-post-test--note :origin 'file :lines nil :code nil) t)
            :to-equal '(:place (:file "src/a.clj") :body "Use a constant.")))

  (it "puts a note on a renamed file on its new path"
    (expect (plist-get (reviewnator-notes-comment
                        (reviewnator-post-test--note :origin 'file :lines nil :code nil
                                                   :status 'renamed :file "src/new.clj"
                                                   :old-file "src/old.clj")
                        t)
                       :place)
            :to-equal '(:file "src/new.clj")))

  (it "puts a note on a deleted file on its old path"
    (expect (plist-get (reviewnator-notes-comment
                        (reviewnator-post-test--note :origin 'file :lines nil :code nil
                                                   :side 'old :status 'deleted
                                                   :file "src/gone.clj")
                        t)
                       :place)
            :to-equal '(:file "src/gone.clj")))

  (it "puts an outdated note whose file is still changed on the file, quoting the old code"
    (expect (reviewnator-notes-comment
             (reviewnator-post-test--note :lines '(42 . 47) :outdated t) t)
            :to-equal
            (list :place '(:file "src/a.clj")
                  :body (concat "On `src/a.clj` L42-47 at `0123456789ab`"
                                " (the code has changed since):\n\n"
                                "```clojure\n(a)\n(b)\n(c)\n```\n\nUse a constant."))))

  (it "puts an outdated note whose file is no longer changed on the pull request"
    (expect (reviewnator-notes-comment
             (reviewnator-post-test--note :lines '(42 . 42) :outdated t) nil)
            :to-equal
            (list :place nil
                  :body (concat "On `src/a.clj` L42 at `0123456789ab`"
                                " (the code has changed since):\n\n"
                                "```clojure\n(a)\n(b)\n(c)\n```\n\nUse a constant."))))

  (it "puts a General note on the pull request"
    (expect (reviewnator-notes-comment
             (list :id 2 :origin 'general :instruction "Nice work.\n") nil)
            :to-equal '(:place nil :body "Nice work.")))

  (it "puts a Description note on the pull request, after its quote"
    (expect (reviewnator-notes-comment
             (list :id 3 :origin 'description :quote "First line.\n\nSecond line.\n"
                   :instruction "Say why.")
             nil)
            :to-equal '(:place nil
                        :body "> First line.\n>\n> Second line.\n\nSay why."))))

(describe "The default of the submit choice"
  (it "is the last choice of the review, stored as :post-mode"
    (expect (reviewnator-post-default '(:id 1 :post-mode drafts)) :to-equal "Post as drafts")
    (expect (reviewnator-post-default '(:id 1 :post-mode published))
            :to-equal "Post and publish now")
    (expect (reviewnator-post-default '(:id 1 :post-mode copy)) :to-equal "Copy as Markdown"))

  (it "is Post as drafts for a state file without :post-mode"
    (expect (reviewnator-post-default '(:id 1 :kind peer)) :to-equal "Post as drafts")))

(describe "reviewnator-notes-posted-p"
  (it "is true for a note posted to a code host"
    (expect (reviewnator-notes-posted-p
             '(:id 1 :sent (:batch 1 :number 1 :target bitbucket :comment-id 7
                            :comment-link "L" :pending t)))
            :to-be-truthy))

  (it "is false for a sent mark without the comment keys, and for an unsent note"
    (expect (reviewnator-notes-posted-p
             '(:id 1 :sent (:batch 1 :number 1 :time "2026-12-16T09:05:00+01:00"
                            :target copied :target-title "copied")))
            :not :to-be-truthy)
    (expect (reviewnator-notes-posted-p '(:id 1)) :not :to-be-truthy)))

(defconst reviewnator-post-test--old-commit "0123456789abcdef0123456789abcdef01234567"
  "A commit an Outdated note was written on.")

(defun reviewnator-post-test--open (fixture &rest fields)
  "Open FIXTURE's review as a peer review on the fake host; return its worktree.
FIELDS go to `reviewnator-fake-host-setup'."
  (apply #'reviewnator-fake-host-setup fixture fields)
  (let* ((worktree (reviewnator-status-fixture-open fixture))
         (file (reviewnator-git-state-file worktree)))
    (reviewnator-git-write-state file (thread-first (reviewnator-git-read-state file)
                                                  (plist-put :host 'fake)
                                                  (plist-put :kind 'peer)))
    worktree))

(defun reviewnator-post-test--add-notes (worktree)
  "Store five notes of every kind in WORKTREE's review, at the reviewed commit.
In batch order they are: a General note (2), old-side lines 2-4 of
deleted.txt (5), line 5 of edited.txt (1), an Outdated note on line 30
of edited.txt (4) and the whole file other.txt (3)."
  (let ((git-dir (reviewnator-git-dir worktree))
        (tip (reviewnator-fixture-git worktree "rev-parse" "refs/reviewnator/1/tip")))
    (dolist (note `((:origin stock-hunk :side new :file "edited.txt" :status modified
                     :lines (5 . 5) :code "edited line 5 CHANGED BY PR\n"
                     :instruction "Fix five.\n" :commit ,tip)
                    (:origin general :instruction "Overall fine.")
                    (:origin file :side new :file "other.txt" :status modified :lines nil
                     :instruction "Split it." :commit ,tip)
                    (:origin stock-hunk :side new :file "edited.txt" :status modified
                     :lines (30 . 30) :code "edited line 30\n" :instruction "Old thing."
                     :commit ,reviewnator-post-test--old-commit :outdated t)
                    (:origin stock-hunk :side old :file "deleted.txt" :status deleted
                     :lines (2 . 4) :code "deleted line 2\n" :instruction "Why removed?"
                     :commit ,tip)))
      (reviewnator-notes-add git-dir note))))

(defun reviewnator-post-test--notes (worktree)
  "Return the notes of WORKTREE's review."
  (plist-get (reviewnator-notes-read (reviewnator-git-dir worktree)) :notes))

(defun reviewnator-post-test--sent (worktree)
  "Return (ID BATCH NUMBER TARGET TITLE COMMENT-ID PENDING) of WORKTREE's notes.
Unsent notes give (ID)."
  (mapcar (lambda (note)
            (let ((sent (plist-get note :sent)))
              (if sent
                  (list (plist-get note :id) (plist-get sent :batch) (plist-get sent :number)
                        (plist-get sent :target) (plist-get sent :target-title)
                        (plist-get sent :comment-id) (plist-get sent :pending))
                (list (plist-get note :id)))))
          (seq-sort-by (lambda (note) (plist-get note :id)) #'<
                       (reviewnator-post-test--notes worktree))))

(defun reviewnator-post-test--submit (worktree)
  "Run `reviewnator-submit' from the status buffer of WORKTREE."
  (reviewnator-status-fixture-show worktree)
  (call-interactively #'reviewnator-submit))

(describe "Posting a batch in a peer review, on the fake host"
  :var (fixture worktree messages prompts choice)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (reviewnator-fixture-create)
          messages nil
          prompts nil
          choice "Post as drafts")
    (spy-on 'message :and-call-fake
            (lambda (format &rest args)
              (when format (push (apply #'format-message format args) messages))))
    (spy-on 'completing-read :and-call-fake
            (lambda (prompt collection &rest args)
              (push (list prompt (if (functionp collection)
                                     (all-completions "" collection)
                                   collection)
                          (nth 4 args))
                    prompts)
              choice))
    (spy-on 'display-warning))
  (after-each
    (reviewnator-status-fixture-kill-buffers)
    (when fixture (reviewnator-fixture-delete fixture)))

  (it "refuses when no note is unsent, and asks the host nothing"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-post-test--open fixture :fail '(pull-request)))
      (expect (reviewnator-post-test--submit worktree)
              :to-throw 'user-error '("No unsent review notes"))))

  (it "posts every note as one comment in batch order, as drafts by default"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-post-test--open fixture))
      (reviewnator-post-test--add-notes worktree)
      (reviewnator-post-test--submit worktree)
      (expect (car prompts)
              :to-equal '("Post the notes of #1 (default Post as drafts): "
                          ("Post as drafts" "Post and publish now" "Copy as Markdown")
                          "Post as drafts"))
      (expect (mapcar (lambda (comment)
                        (list (plist-get comment :place) (plist-get comment :body)
                              (plist-get comment :drafts)))
                      (plist-get reviewnator-fake-host :comments))
              :to-equal
              `((nil "Overall fine." t)
                ((:file "deleted.txt" :side old :first 2 :last 4) "Why removed?" t)
                ((:file "edited.txt" :side new :first 5 :last 5) "Fix five." t)
                ((:file "edited.txt")
                 ,(concat "On `edited.txt` L30 at `0123456789ab` (the code has changed since):"
                          "\n\n```txt\nedited line 30\n```\n\nOld thing.")
                 t)
                ((:file "other.txt") "Split it." t)))
      (expect (reviewnator-post-test--sent worktree)
              :to-equal '((1 1 3 fake "Fake (drafts)" 103 t)
                          (2 1 1 fake "Fake (drafts)" 101 t)
                          (3 1 5 fake "Fake (drafts)" 105 t)
                          (4 1 4 fake "Fake (drafts)" 104 t)
                          (5 1 2 fake "Fake (drafts)" 102 t)))
      (expect (plist-get (plist-get (car (reviewnator-post-test--notes worktree)) :sent)
                         :comment-link)
              :to-equal "fake:fixture/repo/1/comments/103")
      (expect (car messages) :to-equal "Batch 1 posted to Fake as drafts: 5 comments")
      (expect (plist-get (reviewnator-git-read-state (reviewnator-git-state-file worktree))
                         :post-mode)
              :to-be 'drafts)
      (expect 'display-warning :not :to-have-been-called)))

  (it "posts a note far from every hunk on its file, quoting the code, and one in a hunk inline"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-post-test--open fixture))
      (let ((git-dir (reviewnator-git-dir worktree))
            (tip (reviewnator-fixture-git worktree "rev-parse" "refs/reviewnator/1/tip")))
        (reviewnator-notes-add git-dir `(:origin stock-hunk :side new :file "edited.txt"
                                       :status modified :lines (20 . 21)
                                       :code "edited line 20\nedited line 21\n"
                                       :instruction "Far away." :commit ,tip))
        (reviewnator-notes-add git-dir `(:origin stock-hunk :side new :file "edited.txt"
                                       :status modified :lines (7 . 8)
                                       :code "edited line 7\nedited line 8\n"
                                       :instruction "Context." :commit ,tip)))
      (reviewnator-post-test--submit worktree)
      (expect (mapcar (lambda (comment)
                        (list (plist-get comment :place) (plist-get comment :body)))
                      (plist-get reviewnator-fake-host :comments))
              :to-equal
              `(((:file "edited.txt" :side new :first 7 :last 8) "Context.")
                ((:file "edited.txt")
                 ,(concat "`edited.txt` L20-21:\n"
                          "```txt\nedited line 20\nedited line 21\n```\n\nFar away."))))))

  (it "publishes at once, and offers the last choice as the default next time"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-post-test--open fixture)
            choice "Post and publish now")
      (reviewnator-notes-add (reviewnator-git-dir worktree)
                           '(:origin general :instruction "One."))
      (reviewnator-post-test--submit worktree)
      (expect (plist-get (car (plist-get reviewnator-fake-host :comments)) :drafts) :to-be nil)
      (expect (reviewnator-post-test--sent worktree)
              :to-equal '((1 1 1 fake "Fake (published)" 101 nil)))
      (expect (car messages) :to-equal "Batch 1 posted to Fake as published: 1 comment")
      (reviewnator-notes-add (reviewnator-git-dir worktree)
                           '(:origin general :instruction "Two."))
      (reviewnator-post-test--submit worktree)
      (expect (nth 2 (car prompts)) :to-equal "Post and publish now")))

  (it "stops at the first failure, and a rerun posts only the rest under a new batch"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-post-test--open fixture :fail-comment 3))
      (reviewnator-post-test--add-notes worktree)
      (expect (reviewnator-post-test--submit worktree)
              :to-throw 'user-error
              '("#1: note 3 (edited.txt:5) not posted: fake post-comment failed. 2 of 5 posted."))
      (expect (reviewnator-post-test--sent worktree)
              :to-equal '((1) (2 1 1 fake "Fake (drafts)" 101 t) (3) (4)
                          (5 1 2 fake "Fake (drafts)" 102 t)))
      (setq reviewnator-fake-host (plist-put reviewnator-fake-host :fail-comment nil))
      (reviewnator-post-test--submit worktree)
      (expect (reviewnator-post-test--sent worktree)
              :to-equal '((1 2 1 fake "Fake (drafts)" 104 t)
                          (2 1 1 fake "Fake (drafts)" 101 t)
                          (3 2 3 fake "Fake (drafts)" 106 t)
                          (4 2 2 fake "Fake (drafts)" 105 t)
                          (5 1 2 fake "Fake (drafts)" 102 t)))
      (expect (length (plist-get reviewnator-fake-host :comments)) :to-equal 5)
      (expect (car messages) :to-equal "Batch 2 posted to Fake as drafts: 3 comments")))

  (it "warns when drafts came back published, and marks them not pending"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-post-test--open fixture :publishes-drafts t))
      (reviewnator-notes-add (reviewnator-git-dir worktree)
                           '(:origin general :instruction "One."))
      (reviewnator-notes-add (reviewnator-git-dir worktree)
                           '(:origin file :side new :file "other.txt" :status modified
                             :lines nil :instruction "Two."))
      (reviewnator-post-test--submit worktree)
      (expect (reviewnator-post-test--sent worktree)
              :to-equal '((1 1 1 fake "Fake (drafts)" 101 nil)
                          (2 1 2 fake "Fake (drafts)" 102 nil)))
      (expect 'display-warning :to-have-been-called-times 1)
      (let ((args (spy-calls-args-for 'display-warning 0)))
        (expect (car args) :to-be 'reviewnator)
        (expect (nth 1 args)
                :to-equal (concat "#1: Fake published 2 comments at once, though drafts"
                                  " were asked for: note 1 (Pull request),"
                                  " note 2 (other.txt (whole file)). The author sees them."))
        (expect (nth 2 args) :to-be :warning))))

  (it "passes the full SHA of the reviewed commit with each comment"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-post-test--open fixture))
      (reviewnator-notes-add (reviewnator-git-dir worktree)
                           '(:origin general :instruction "One."))
      (reviewnator-post-test--submit worktree)
      (expect (plist-get (car (plist-get reviewnator-fake-host :comments)) :commit)
              :to-equal (reviewnator-fixture-git (plist-get fixture :agent) "rev-parse"
                                               (plist-get fixture :source)))))

  (it "refuses to publish now while drafts wait on a host where they block it"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-post-test--open
                      fixture :capabilities '(:publish-drafts t :drafts-block-publishing t)
                      :waiting-drafts 3)
            choice "Post and publish now")
      (reviewnator-post-test--add-notes worktree)
      (expect (reviewnator-post-test--submit worktree) :to-throw 'user-error)
      (expect (plist-get reviewnator-fake-host :comments) :to-be nil)
      (expect (seq-every-p #'cdr (reviewnator-post-test--sent worktree)) :to-be nil)))

  (it "names the waiting drafts and the way out in the refusal"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-post-test--open
                      fixture :capabilities '(:publish-drafts t :drafts-block-publishing t)
                      :waiting-drafts 3)
            choice "Post and publish now")
      (reviewnator-notes-add (reviewnator-git-dir worktree)
                           '(:origin general :instruction "One."))
      (expect (condition-case err (reviewnator-post-test--submit worktree)
                (user-error (cadr err)))
              :to-equal (concat "#1 has 3 draft comments waiting on Fake. Post as drafts,"
                                " or publish them with C-c r V, Comment."))
      (expect (plist-get reviewnator-fake-host :comments) :to-be nil)))

  (it "refuses to publish now, posting nothing, when counting the waiting drafts fails"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-post-test--open
                      fixture :capabilities '(:publish-drafts t :drafts-block-publishing t)
                      :fail '(waiting-drafts))
            choice "Post and publish now")
      (reviewnator-post-test--add-notes worktree)
      (expect (reviewnator-post-test--submit worktree)
              :to-throw 'user-error
              '("#1: Fake request failed on the fake host: fake waiting-drafts failed"))
      (expect (plist-get reviewnator-fake-host :comments) :to-be nil)
      (expect (seq-every-p #'cdr (reviewnator-post-test--sent worktree)) :to-be nil)))

  (it "publishes now when no draft waits, or when drafts do not block it"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-post-test--open
                      fixture :capabilities '(:publish-drafts t :drafts-block-publishing t)
                      :waiting-drafts 0)
            choice "Post and publish now")
      (reviewnator-notes-add (reviewnator-git-dir worktree)
                           '(:origin general :instruction "One."))
      (reviewnator-post-test--submit worktree)
      (expect (length (plist-get reviewnator-fake-host :comments)) :to-equal 1)
      (setq reviewnator-fake-host (thread-first reviewnator-fake-host
                                              (plist-put :capabilities nil)
                                              (plist-put :waiting-drafts 3)))
      (reviewnator-notes-add (reviewnator-git-dir worktree)
                           '(:origin general :instruction "Two."))
      (reviewnator-post-test--submit worktree)
      (expect (length (plist-get reviewnator-fake-host :comments)) :to-equal 2)))

  (it "posts as drafts while drafts wait on a host where they block publishing"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-post-test--open
                      fixture :capabilities '(:publish-drafts t :drafts-block-publishing t)
                      :waiting-drafts 3))
      (reviewnator-notes-add (reviewnator-git-dir worktree)
                           '(:origin general :instruction "One."))
      (reviewnator-post-test--submit worktree)
      (expect (length (plist-get reviewnator-fake-host :comments)) :to-equal 1)))

  (it "refuses when the pull request has commits newer than the reviewed commit"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-post-test--open fixture))
      (setq reviewnator-fake-host
            (plist-put reviewnator-fake-host :facts
                       (plist-put (plist-get reviewnator-fake-host :facts)
                                  :source-hash "ffffffffffff")))
      (reviewnator-post-test--add-notes worktree)
      (expect (reviewnator-post-test--submit worktree)
              :to-throw 'user-error
              '("#1 has new commits on Fake. Type R to refresh, then submit."))
      (expect prompts :to-be nil)
      (expect (plist-get reviewnator-fake-host :comments) :to-be nil)
      (expect (seq-every-p #'cdr (reviewnator-post-test--sent worktree)) :to-be nil)))

  (it "copies the batch as Markdown when asked to, as in an agent review"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-post-test--open fixture)
            choice "Copy as Markdown")
      (reviewnator-notes-add (reviewnator-git-dir worktree)
                           '(:origin general :instruction "One."))
      (reviewnator-post-test--submit worktree)
      (expect (current-kill 0) :to-match "\\`## Review of PR #1: ")
      (expect (reviewnator-post-test--sent worktree)
              :to-equal '((1 1 1 copied "copied" nil nil)))
      (expect (plist-get reviewnator-fake-host :comments) :to-be nil)
      (expect (plist-get (reviewnator-git-read-state (reviewnator-git-state-file worktree))
                         :post-mode)
              :to-be 'copy)))

  (it "posts a note copied in an agent review and reopened after a toggle"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-post-test--open fixture))
      (let ((git-dir (reviewnator-git-dir worktree)))
        (reviewnator-notes-add git-dir '(:origin general :instruction "One."))
        (reviewnator-notes-mark-sent git-dir '(1) 'copied "copied")
        (reviewnator-notes-reopen git-dir 1))
      (reviewnator-post-test--submit worktree)
      (expect (reviewnator-post-test--sent worktree)
              :to-equal '((1 2 1 fake "Fake (drafts)" 101 t)))))

  (it "leaves an agent review to the chat flow"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-post-test--open fixture))
      (let ((file (reviewnator-git-state-file worktree)))
        (reviewnator-git-write-state file (plist-put (reviewnator-git-read-state file)
                                                   :kind 'agent)))
      (reviewnator-notes-add (reviewnator-git-dir worktree)
                           '(:origin general :instruction "One."))
      (spy-on 'reviewnator-magit-eca-available-p :and-return-value nil)
      (reviewnator-post-test--submit worktree)
      (expect prompts :to-be nil)
      (expect (plist-get reviewnator-fake-host :comments) :to-be nil)
      (expect (reviewnator-post-test--sent worktree)
              :to-equal '((1 1 1 copied "copied" nil nil))))))

(describe "A posted note in the review status buffer"
  :var (fixture worktree)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (reviewnator-fixture-create))
    (spy-on 'completing-read :and-return-value "Post as drafts")
    (spy-on 'message))
  (after-each
    (when (get-buffer reviewnator-notes-compose-buffer-name)
      (kill-buffer reviewnator-notes-compose-buffer-name))
    (reviewnator-status-fixture-kill-buffers)
    (when fixture (reviewnator-fixture-delete fixture)))

  (it "shows under a batch heading that names the host, opens with RET, and refuses reopen and e"
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-post-test--open fixture))
      (reviewnator-notes-add (reviewnator-git-dir worktree)
                           '(:origin general :instruction "One."))
      (reviewnator-post-test--submit worktree)
      (with-current-buffer (reviewnator-status-fixture-show worktree)
        (let* ((batch (car (oref (reviewnator-status-fixture-section 'reviewnator-sent-notes)
                                 children)))
               (heading (string-trim (buffer-substring-no-properties
                                      (oref batch start) (oref batch content)))))
          (expect heading :to-match "\\`Batch 1 · [0-9][0-9]:[0-9][0-9] · Fake (drafts)\\'")
          (reviewnator-status-fixture-goto (car (oref batch children)))
          (spy-on 'browse-url)
          (reviewnator-status-fixture-press "RET")
          (expect 'browse-url :to-have-been-called-with "fake:fixture/repo/1/comments/101")
          (expect (call-interactively #'reviewnator-note-reopen)
                  :to-throw 'user-error '("Posted to Fake: edit it there"))
          (expect (reviewnator-status-fixture-press "e")
                  :to-throw 'user-error '("Posted to Fake: edit it there"))))
      (expect (plist-get (car (reviewnator-post-test--notes worktree)) :sent) :to-be-truthy))))

(provide 'reviewnator-post-test)
;;; reviewnator-post-test.el ends here
