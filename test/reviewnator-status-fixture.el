;;; reviewnator-status-fixture.el --- Status buffer test helpers -*- lexical-binding: t; -*-

;;; Commentary:

;; Helpers for the Magit smoke tests: open the fixture's review with the
;; real open step, show its real Magit status buffer, read the files that
;; a diff section lists, move point to a file or hunk, and press a key.
;; Call them inside `reviewnator-fixture-with-environment'.

;;; Code:

(require 'magit)
(require 'reviewnator-git)
(require 'reviewnator-fixture
         (expand-file-name "reviewnator-fixture"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defun reviewnator-status-fixture-open (fixture)
  "Open FIXTURE's review with the real open step and return its worktree."
  (reviewnator-git-open
   (list :link (reviewnator-fixture-link fixture)
         :workspace "fixture" :repo "repo" :id (plist-get fixture :id)
         :clone (plist-get fixture :clone)
         :source (plist-get fixture :source)
         :destination (plist-get fixture :destination)
         :title "The fixture pull request" :author "Agent"
         :description "Changes." :state 'open)))

(defun reviewnator-status-fixture-show (directory)
  "Show the Magit status buffer of DIRECTORY with `magit-status-setup-buffer'.
Return the buffer, which is also current."
  (let ((buffer (magit-status-setup-buffer (file-name-as-directory directory))))
    (set-buffer (or buffer (magit-get-mode-buffer 'magit-status-mode)))
    (current-buffer)))

(defun reviewnator-status-fixture-kill-buffers ()
  "Kill every Magit buffer and every buffer of a fixture directory.
Then make a buffer outside the fixture current, so the next test starts
from a new status buffer in a directory that exists."
  (dolist (buffer (buffer-list))
    (when (with-current-buffer buffer
            (or (derived-mode-p 'magit-mode)
                magit-buffer-revision
                (string-prefix-p (expand-file-name "reviewnator-fixture-"
                                                   temporary-file-directory)
                                 (expand-file-name default-directory))))
      (kill-buffer buffer)))
  (set-buffer (get-buffer-create " *reviewnator-test*"))
  (setq default-directory (file-name-as-directory temporary-file-directory)))

(defun reviewnator-status-fixture-section (type)
  "Return the top-level section of TYPE in the current status buffer, or nil."
  (seq-find (lambda (section) (eq (oref section type) type))
            (oref magit-root-section children)))

(defun reviewnator-status-fixture-heading (type)
  "Return the heading text of the section of TYPE, without properties, or nil."
  (when-let* ((section (reviewnator-status-fixture-section type)))
    (string-trim (buffer-substring-no-properties (oref section start)
                                                 (oref section content)))))

(defun reviewnator-status-fixture-file-label (file-section)
  "Return FILE-SECTION as `FILE', or `OLD -> NEW' for a renamed file."
  (let ((file (oref file-section value))
        (source (oref file-section source)))
    (if source (format "%s -> %s" source file) file)))

(defun reviewnator-status-fixture-files (type)
  "Return the labels of the files that the section of TYPE lists.
See `reviewnator-status-fixture-file-label'.  Nil when the section is absent."
  (when-let* ((section (reviewnator-status-fixture-section type)))
    (mapcar #'reviewnator-status-fixture-file-label
            (seq-filter (lambda (child) (eq (oref child type) 'file))
                        (oref section children)))))

(defun reviewnator-status-fixture-file-section (type file)
  "Return the file section of FILE (its new name) in the section of TYPE."
  (seq-find (lambda (child) (and (eq (oref child type) 'file)
                                 (equal (oref child value) file)))
            (oref (reviewnator-status-fixture-section type) children)))

(defun reviewnator-status-fixture-hunks (type file)
  "Return the hunk sections of FILE in the section of TYPE."
  (seq-filter (lambda (child) (eq (oref child type) 'hunk))
              (oref (reviewnator-status-fixture-file-section type file) children)))

(defun reviewnator-status-fixture-goto (section)
  "Move point to the heading of SECTION and make it current."
  (goto-char (oref section start))
  (magit-section-update-highlight))

(defun reviewnator-status-fixture-press (key)
  "Run the command that KEY runs in the current buffer, as a keypress would."
  (let* ((command (key-binding (kbd key)))
         (this-command command)
         (last-command-event (aref (kbd key) (1- (length (kbd key))))))
    (unless (commandp command)
      (error "Fixture: %s runs no command here" key))
    (call-interactively command)
    command))

(provide 'reviewnator-status-fixture)
;;; reviewnator-status-fixture.el ends here
