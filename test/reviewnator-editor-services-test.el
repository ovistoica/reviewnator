;;; reviewnator-editor-services-test.el --- Tests of editor services -*- lexical-binding: t; -*-

;;; Commentary:

;; Editor services in buffers of a review worktree, on the fixture review:
;; the LSP root is known before `lsp' runs, CIDER is off, ECA resolves the
;; main clone's session and adds no folder, and finish leaves nothing in
;; the LSP or ECA sessions.
;;
;; lsp-mode and eca are real (development dependencies); no server starts.
;; `lsp-session-file' is a temp file (set in `reviewnator-fixture').  The
;; `.txt' files of the fixture open in `text-mode'; a `text-mode-hook'
;; entry plays the part of `lsp' and of CIDER's `clojure-mode-hook' entry.
;; CIDER is not installed: a stand-in `cider-mode' is defined here.

;;; Code:

(require 'buttercup)
(require 'reviewnator-status-fixture
         (expand-file-name "reviewnator-status-fixture"
                           (file-name-directory (or load-file-name buffer-file-name))))
(require 'lsp-mode)
(require 'eca-chat)

(unless (featurep 'cider-mode)
  (define-minor-mode cider-mode
    "Stand-in for CIDER's minor mode: the tests do not install CIDER."
    :lighter " cider")
  (provide 'cider-mode))

(defun reviewnator-editor-services-test--visit (directory file)
  "Visit FILE of DIRECTORY and return its buffer."
  (find-file-noselect (expand-file-name file directory)))

(defun reviewnator-editor-services-test--session-file ()
  "Return the text of `lsp-session-file', or \"\" when it is absent."
  (if (file-exists-p lsp-session-file)
      (with-temp-buffer
        (insert-file-contents lsp-session-file)
        (buffer-string))
    ""))

(defun reviewnator-editor-services-test--canonical (directory)
  "Return DIRECTORY as lsp-mode names a session folder."
  (lsp-f-canonical (file-truename directory)))

(defun reviewnator-editor-services-test--reset-lsp ()
  "Start from an empty LSP session, in memory and on disk."
  (setq lsp--session nil)
  (when (file-exists-p lsp-session-file)
    (delete-file lsp-session-file)))

(defvar reviewnator-editor-services-test--root nil
  "The root that `lsp' would compute for the last visited file.")

(defun reviewnator-editor-services-test--record-root ()
  "Record the root that `lsp' would compute for this buffer, as a mode hook."
  (setq reviewnator-editor-services-test--root
        (lsp--calculate-root (lsp-session) buffer-file-name)))

(describe "LSP in a review worktree"
  :var (fixture clone worktree)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (require 'reviewnator)
    (reviewnator-editor-services-test--reset-lsp)
    (setq fixture (reviewnator-fixture-create)
          clone (plist-get fixture :clone)
          reviewnator-editor-services-test--root nil)
    (reviewnator-fixture-with-environment
      (setq worktree (file-name-as-directory (reviewnator-status-fixture-open fixture))))
    ;; What `lsp' asks first: the root of the file, from the session.
    (spy-on 'lsp--find-root-interactively)
    (add-hook 'text-mode-hook #'reviewnator-editor-services-test--record-root))
  (after-each
    (remove-hook 'text-mode-hook #'reviewnator-editor-services-test--record-root)
    (reviewnator-status-fixture-kill-buffers)
    (when fixture (reviewnator-fixture-delete fixture))
    (reviewnator-editor-services-test--reset-lsp))

  (it "knows the review worktree as root before lsp runs, so it never asks"
    (reviewnator-fixture-with-environment
      (reviewnator-editor-services-test--visit worktree "edited.txt"))
    (expect reviewnator-editor-services-test--root
            :to-equal (reviewnator-editor-services-test--canonical worktree))
    (expect 'lsp--find-root-interactively :not :to-have-been-called)
    (expect (reviewnator-editor-services-test--session-file)
            :to-match (regexp-quote (reviewnator-editor-services-test--canonical worktree))))

  (it "leaves the roots of other projects alone"
    (reviewnator-fixture-with-environment
      (reviewnator-editor-services-test--visit clone "edited.txt"))
    (expect (lsp-session-folders (lsp-session)) :to-equal nil)
    (expect 'lsp--find-root-interactively :to-have-been-called))

  (it "is removed from the session and its file at finish"
    (reviewnator-fixture-with-environment
      (reviewnator-editor-services-test--visit worktree "edited.txt")
      (spy-on 'yes-or-no-p :and-return-value t)
      (expect (reviewnator-finish-review (list :worktree worktree
                                             :git-dir (reviewnator-git-dir worktree)))
              :to-be-truthy))
    (expect (lsp-session-folders (lsp-session)) :to-equal nil)
    (expect (reviewnator-editor-services-test--session-file)
            :not :to-match (regexp-quote "review-1"))))

(describe "The first review file of an Emacs session, before lsp-mode loads"
  :var (fixture worktree)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (reviewnator-fixture-create))
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-status-fixture-open fixture))))
  (after-each
    (reviewnator-status-fixture-kill-buffers)
    (when fixture (reviewnator-fixture-delete fixture)))

  (it "gets the review worktree as LSP root when lsp loads lsp-mode"
    (let* ((session-file (expand-file-name "lsp-session-v1"
                                           (make-temp-file "reviewnator-lsp-" t)))
           (program
            `(progn
               (setq load-path ',load-path)
               (setq lsp-session-file ,session-file)
               ;; As `setup-reviewnator.el': load reviewnator for a review file
               ;; when its major mode is set up.
               (require 'reviewnator-git)
               (defun test-load-reviewnator ()
                 (unless (featurep 'reviewnator)
                   (when (and buffer-file-name
                              (reviewnator-git-review-worktree-root
                               (file-name-directory buffer-file-name)))
                     (require 'reviewnator)
                     (reviewnator-prepare-editor-services))))
               (add-hook 'change-major-mode-after-body-hook #'test-load-reviewnator)
               ;; As `lsp' from a mode hook: it loads lsp-mode, then asks the root.
               (add-hook 'text-mode-hook
                         (lambda ()
                           (require 'lsp-mode)
                           (advice-add 'lsp--find-root-interactively :override
                                       (lambda (&rest _) (princ "prompt\n") nil))
                           (princ (format "root %s\n"
                                          (lsp--calculate-root (lsp-session)
                                                               buffer-file-name)))))
               (find-file-noselect ,(expand-file-name "edited.txt" worktree)))))
      (with-temp-buffer
        (let ((exit (call-process (expand-file-name invocation-name invocation-directory)
                                  nil t nil "-Q" "--batch"
                                  "--eval" (prin1-to-string program))))
          (expect exit :to-equal 0)
          (expect (buffer-string) :not :to-match "^prompt$")
          (expect (buffer-string)
                  :to-match (concat "^root "
                                    (regexp-quote
                                     (reviewnator-editor-services-test--canonical worktree))
                                    "$")))))))

(describe "CIDER in a review worktree"
  :var (fixture clone worktree)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (require 'reviewnator)
    (setq fixture (reviewnator-fixture-create)
          clone (plist-get fixture :clone))
    (reviewnator-fixture-with-environment
      (setq worktree (file-name-as-directory (reviewnator-status-fixture-open fixture))))
    ;; As CIDER's `clojure-mode-hook' entry.
    (add-hook 'text-mode-hook #'cider-mode))
  (after-each
    (remove-hook 'text-mode-hook #'cider-mode)
    (reviewnator-status-fixture-kill-buffers)
    (when fixture (reviewnator-fixture-delete fixture)))

  (it "is off in source buffers, and stays off when a REPL turns it on everywhere"
    (reviewnator-fixture-with-environment
      (with-current-buffer (reviewnator-editor-services-test--visit worktree "edited.txt")
        (expect cider-mode :not :to-be-truthy)
        (cider-mode 1)
        (expect cider-mode :not :to-be-truthy))))

  (it "stays on in buffers of other projects"
    (reviewnator-fixture-with-environment
      (with-current-buffer (reviewnator-editor-services-test--visit clone "edited.txt")
        (expect cider-mode :to-be-truthy)))))

(describe "ECA in a review worktree"
  :var (fixture clone worktree session)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (require 'reviewnator)
    (setq fixture (reviewnator-fixture-create)
          clone (plist-get fixture :clone))
    (reviewnator-fixture-with-environment
      (setq worktree (file-name-as-directory (reviewnator-status-fixture-open fixture))))
    (setq eca--sessions nil
          session (make-eca--session :id 1 :status 'started
                                     :workspace-folders (list (directory-file-name clone))))
    (setq eca--sessions (list (cons 1 session)))
    (spy-on 'eca-api-notify))
  (after-each
    (setq eca--sessions nil)
    (reviewnator-status-fixture-kill-buffers)
    (when fixture (reviewnator-fixture-delete fixture)))

  (it "resolves the main clone's session from a source buffer and adds no folder"
    (let ((eca-worktree-mode 'merged))
      (reviewnator-fixture-with-environment
        (with-current-buffer (reviewnator-editor-services-test--visit worktree "edited.txt")
          (expect (eca-session) :to-be session)))
      (expect (eca--session-workspace-folders session)
              :to-equal (list (directory-file-name clone)))
      (expect 'eca-api-notify :not :to-have-been-called)))

  (it "resolves the main clone's session from the review status buffer and adds no folder"
    (let ((eca-worktree-mode 'merged))
      (reviewnator-fixture-with-environment
        (reviewnator-status-fixture-show worktree)
        (expect (eca-session) :to-be session))
      (expect (eca--session-workspace-folders session)
              :to-equal (list (directory-file-name clone)))))

  (it "removes the review worktree from a session at finish if it got in"
    (setf (eca--session-workspace-folders session)
          (list (directory-file-name clone) (directory-file-name worktree)))
    (reviewnator-fixture-with-environment
      (spy-on 'yes-or-no-p :and-return-value t)
      (expect (reviewnator-finish-review (list :worktree worktree
                                             :git-dir (reviewnator-git-dir worktree)))
              :to-be-truthy))
    (expect (eca--session-workspace-folders session)
            :to-equal (list (directory-file-name clone))))

  (it "finishes when the review worktree is the only folder of a session"
    (setf (eca--session-workspace-folders session) (list (directory-file-name worktree)))
    (reviewnator-fixture-with-environment
      (spy-on 'yes-or-no-p :and-return-value t)
      (expect (reviewnator-finish-review (list :worktree worktree
                                             :git-dir (reviewnator-git-dir worktree)))
              :to-be-truthy))
    (expect (file-exists-p worktree) :not :to-be-truthy)))

(describe "Finish of a review whose worktree is gone, from the Restore or Finish offer"
  :var (fixture clone worktree session)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (require 'reviewnator)
    (reviewnator-editor-services-test--reset-lsp)
    (setq fixture (reviewnator-fixture-create)
          clone (plist-get fixture :clone))
    (reviewnator-fixture-with-environment
      (setq worktree (file-name-as-directory (reviewnator-status-fixture-open fixture)))
      ;; Puts the review worktree into the LSP session.
      (reviewnator-editor-services-test--visit worktree "edited.txt"))
    (setq eca--sessions nil
          session (make-eca--session :id 1 :status 'started
                                     :workspace-folders
                                     (list (directory-file-name clone)
                                           (directory-file-name worktree))))
    (setq eca--sessions (list (cons 1 session)))
    (spy-on 'eca-api-notify)
    (spy-on 'yes-or-no-p :and-return-value t)
    (spy-on 'completing-read :and-return-value "Finish")
    (spy-on 'message :and-call-through))
  (after-each
    (setq eca--sessions nil)
    (reviewnator-status-fixture-kill-buffers)
    (when fixture (reviewnator-fixture-delete fixture))
    (reviewnator-editor-services-test--reset-lsp))

  (defun reviewnator-editor-services-test--finish-missing (clone)
    "Finish the only review of CLONE through the offer for a missing worktree."
    (let ((reviewnator-clone-directories `(("fixture/repo" . ,clone))))
      (reviewnator--open-missing (car (reviewnator-list-reviews)))))

  (defun reviewnator-editor-services-test--finish-errors ()
    "Return the messages of finish functions that failed."
    (seq-filter (lambda (args) (equal (car args) "reviewnator-finish-functions: %s"))
                (spy-calls-all-args 'message)))

  (it "removes the review worktree from the LSP and ECA sessions"
    (delete-directory worktree t)
    (reviewnator-fixture-with-environment
      (expect (reviewnator-editor-services-test--finish-missing clone) :to-equal worktree))
    (expect (reviewnator-editor-services-test--finish-errors) :to-equal nil)
    (expect (lsp-session-folders (lsp-session)) :to-equal nil)
    (expect (reviewnator-editor-services-test--session-file)
            :not :to-match (regexp-quote "review-1"))
    (expect (eca--session-workspace-folders session)
            :to-equal (list (directory-file-name clone)))
    (expect (reviewnator-git-reviews clone) :to-equal nil))

  (it "removes it also when git lost the worktree's place"
    (let ((git-dir (reviewnator-git-dir worktree)))
      (delete-directory worktree t)
      (delete-file (expand-file-name "gitdir" git-dir)))
    (reviewnator-fixture-with-environment
      (expect (reviewnator-editor-services-test--finish-missing clone) :to-equal worktree))
    (expect (reviewnator-editor-services-test--finish-errors) :to-equal nil)
    (expect (lsp-session-folders (lsp-session)) :to-equal nil)
    (expect (eca--session-workspace-folders session)
            :to-equal (list (directory-file-name clone)))
    (expect (reviewnator-git-reviews clone) :to-equal nil)))

;;; reviewnator-editor-services-test.el ends here
