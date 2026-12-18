;;; reviewnator-notes.el --- Review notes of reviewnator -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Ovi Stoica
;; SPDX-License-Identifier: GPL-3.0-or-later

;; This file is not part of GNU Emacs.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Storing review notes, the note compose buffer, the batch text, sent marks
;; and reopen.  This module calls no internals of other packages.
;;
;; The notes of a review are in `reviewnator-notes.eld' in the git directory
;; of its review worktree, a plist (:next-id N :notes (NOTE ...)).  Nothing
;; is cached: every command reads the file.  A note is a plist with
;; :id :origin :side :file :old-file :status :lines :code :diff
;; :instruction :commit :created, and :sent once its batch went out.
;; A posted note's :sent mark also has :comment-id, :comment-link and
;; :pending, from the code host.
;; A note without a file has no :side, :file, :old-file, :status or
;; :lines: a Description note (origin `description') has :quote, the
;; quoted passage of the description, and a General note (origin
;; `general') has no place at all.
;;
;; `reviewnator-notes-location' computes where a note points from the data
;; of the section it starts on.  It is a generic function on the origin;
;; each origin is a method.

;;; Code:

(require 'cl-lib)
(require 'format-spec)
(require 'seq)
(require 'subr-x)
(require 'reviewnator-git)

(declare-function markdown-mode "markdown-mode" ())

;;;; The notes file

(defconst reviewnator-notes-file-name "reviewnator-notes.eld"
  "Name of the notes file in the git directory of a review worktree.")

(defun reviewnator-notes-file (git-dir)
  "Return the notes file of the review whose git directory is GIT-DIR."
  (expand-file-name reviewnator-notes-file-name git-dir))

(defun reviewnator-notes-read (git-dir)
  "Return the notes of the review whose git directory is GIT-DIR.
The value is the plist (:next-id N :notes (NOTE ...)) of the notes file,
with any other keys it holds, or (:next-id 1 :notes nil) when the file
does not exist."
  (let ((file (reviewnator-notes-file git-dir)))
    (if (file-exists-p file)
        (reviewnator-git-read-state file)
      (list :next-id 1 :notes nil))))

(defvar reviewnator-notes-change-functions nil
  "Functions called after the notes of a review changed.
Each is called with the git directory of the review, or with nil when
every review may show its notes differently (the option
`reviewnator-show-notes-under-code' changed).  Every write of a notes
file runs them, so a new, edited, deleted, sent or reopened note is
seen by each.")

(defun reviewnator-notes-write (git-dir notes)
  "Write NOTES, a plist as `reviewnator-notes-read' returns, for GIT-DIR.
Then run `reviewnator-notes-change-functions' with GIT-DIR."
  (reviewnator-git-write-state (reviewnator-notes-file git-dir) notes)
  (run-hook-with-args 'reviewnator-notes-change-functions git-dir))

(defun reviewnator-notes-update (git-dir function)
  "Replace the notes of GIT-DIR by what FUNCTION returns for them.
FUNCTION gets the plist of `reviewnator-notes-read' and returns the new
plist.  Return the new plist."
  (let ((notes (funcall function (reviewnator-notes-read git-dir))))
    (reviewnator-notes-write git-dir notes)
    notes))

(defun reviewnator-notes--put (notes key value)
  "Return a copy of the plist NOTES with KEY set to VALUE."
  (plist-put (copy-sequence notes) key value))

(defun reviewnator-notes-add (git-dir note)
  "Store NOTE, a note plist without :id, in the notes of GIT-DIR.
The note gets the id :next-id, which then counts up, so that an id is
never used twice.  Return the stored note."
  (let (stored)
    (reviewnator-notes-update
     git-dir
     (lambda (notes)
       (let ((id (plist-get notes :next-id)))
         (setq stored (cons :id (cons id note)))
         (reviewnator-notes--put
          (reviewnator-notes--put notes :next-id (1+ id))
          :notes (append (plist-get notes :notes) (list stored))))))
    stored))

(defun reviewnator-notes-get (git-dir id)
  "Return the note with ID among the notes of GIT-DIR, or nil."
  (seq-find (lambda (note) (eql (plist-get note :id) id))
            (plist-get (reviewnator-notes-read git-dir) :notes)))

(defun reviewnator-notes-replace (git-dir note)
  "Put NOTE in place of the stored note of GIT-DIR that has its id."
  (reviewnator-notes-update
   git-dir
   (lambda (notes)
     (reviewnator-notes--put
      notes :notes (mapcar (lambda (old)
                             (if (eql (plist-get old :id) (plist-get note :id)) note old))
                           (plist-get notes :notes))))))

(defun reviewnator-notes-delete (git-dir id)
  "Delete the note with ID from the notes of GIT-DIR.  Its id stays used."
  (reviewnator-notes-update
   git-dir
   (lambda (notes)
     (reviewnator-notes--put
      notes :notes (seq-remove (lambda (note) (eql (plist-get note :id) id))
                               (plist-get notes :notes))))))

(defun reviewnator-notes-unsent (notes)
  "Return the unsent notes of NOTES, the plist of `reviewnator-notes-read'.
A note is unsent while it has no :sent mark."
  (seq-remove (lambda (note) (plist-get note :sent)) (plist-get notes :notes)))

(defun reviewnator-notes-under-code (notes)
  "Return the notes of NOTES that show under the code they apply to.
NOTES is the plist of `reviewnator-notes-read'.  They are the unsent
notes that are not outdated: an Outdated note has no place on the
current code."
  (seq-remove (lambda (note) (plist-get note :outdated)) (reviewnator-notes-unsent notes)))

(defun reviewnator-notes-unsent-count (git-dir)
  "Return the number of unsent notes in the review whose git directory is GIT-DIR.
Return 0 when the notes file does not exist."
  (length (reviewnator-notes-unsent (reviewnator-notes-read git-dir))))

;;;; Where a note points

(defun reviewnator-notes-parse-hunks (diff)
  "Return the ranges of the hunks of DIFF, the output of `git diff -U0'.
Each is (OLD-START OLD-COUNT NEW-START NEW-COUNT)."
  (let ((start 0) hunks)
    (while (string-match
            "^@@ -\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? \\+\\([0-9]+\\)\\(?:,\\([0-9]+\\)\\)? @@"
            diff start)
      (push (list (string-to-number (match-string 1 diff))
                  (if (match-beginning 2) (string-to-number (match-string 2 diff)) 1)
                  (string-to-number (match-string 3 diff))
                  (if (match-beginning 4) (string-to-number (match-string 4 diff)) 1))
            hunks)
      (setq start (match-end 0)))
    (nreverse hunks)))

(defun reviewnator-notes--map-line (hunks line &optional reverse)
  "Return the line on the new side of HUNKS that LINE on their old side is.
HUNKS are ranges as `reviewnator-notes-parse-hunks' returns.  With
REVERSE, map from the new side to the old side.  A line inside a
changed range maps to the start of its replacement."
  (let ((delta 0) result)
    (dolist (hunk hunks)
      (pcase-let ((`(,start ,count ,to-start ,to-count)
                   (if reverse (append (last hunk 2) (butlast hunk 2)) hunk)))
        (unless result
          (cond ((zerop count)
                 (when (> line start) (cl-incf delta to-count)))
                ((>= line (+ start count))
                 (cl-incf delta (- to-count count)))
                ((>= line start)
                 (setq result (max 1 to-start)))))))
    (or result (+ line delta))))

(defun reviewnator-notes--map-range (range hunks reverse)
  "Return RANGE, (FIRST . LAST), mapped through HUNKS.
See `reviewnator-notes--map-line'.  REVERSE maps from the new side to the
old side."
  (cons (reviewnator-notes--map-line hunks (car range) reverse)
        (reviewnator-notes--map-line hunks (cdr range) reverse)))

(cl-defgeneric reviewnator-notes-location (origin data)
  "Return where a note of ORIGIN points, computed from section DATA.
The value is a plist (:origin :side :file :old-file :status :lines
:diff), the place part of a note.  :side is `new' or `old', :file the
repository-relative path on that side, :old-file the old path of a
renamed file, :lines (FIRST . LAST) or nil for a whole file, and :diff
the selected diff lines (stock origins only).

For an origin on a file, DATA always has :file (the new path),
:old-file (the old path of a renamed file, else nil) and :status
\(`modified', `new', `deleted' or `renamed').  The other keys depend on
ORIGIN.  The origins `description' and `general' give a note without a
file; see their methods.  To add an origin, add a method with an (eql
ORIGIN) specializer.  This function is pure.")

(cl-defmethod reviewnator-notes-location ((_origin (eql general)) _data)
  "Return the place of a General note: none, only its origin.
DATA is ignored."
  (list :origin 'general))

(cl-defmethod reviewnator-notes-location ((_origin (eql description)) data)
  "Return the place of a Description note: the quote that DATA has.
DATA has :quote, the passage of the description, as Markdown."
  (list :origin 'description :quote (plist-get data :quote)))

(defun reviewnator-notes-kind (note)
  "Return the kind of NOTE: `general', `description' or `file'.
A note of the origin `general' or `description' has no file; any other
note is on a file."
  (pcase (plist-get note :origin)
    ('general 'general)
    ('description 'description)
    (_ 'file)))

(defun reviewnator-notes-on-file-p (note)
  "Return non-nil when NOTE is on a file: not a General or Description note."
  (eq (reviewnator-notes-kind note) 'file))

(defun reviewnator-notes-quote (note)
  "Return the quote of NOTE when it is a Description note, else nil."
  (and (eq (reviewnator-notes-kind note) 'description)
       (plist-get note :quote)))

(cl-defmethod reviewnator-notes-location ((_origin (eql file)) data)
  "Return the place of a note on the whole file of DATA.
A deleted file gives the old side."
  (list :origin 'file
        :side (if (eq (plist-get data :status) 'deleted) 'old 'new)
        :file (plist-get data :file)
        :old-file (plist-get data :old-file)
        :status (plist-get data :status)
        :lines nil
        :diff nil))

(defun reviewnator-notes--stock-location (origin data)
  "Return the place of a note of ORIGIN on the stock hunk of DATA.
DATA has, besides the common keys of `reviewnator-notes-location':

- :section, `unstaged' (\"To review\") or `staged' (\"Reviewed\");
- :from-start and :to-start, the first old and new line of the hunk;
- :body, the diff lines of the hunk, each without its newline;
- :selected, (FIRST . LAST), 0-based indexes in :body of the selected
  lines, or nil for every line;
- :staged-hunks, the ranges of `git diff --cached -U0' of the file
  (HEAD to index), and :unstaged-hunks, those of `git diff -U0' (index
  to worktree), as `reviewnator-notes-parse-hunks' returns.

The lines are those of the new side, unless only removed lines are
selected or the file is deleted.  New-side lines are numbered as in the
worktree, old-side lines as in `HEAD', the merge-base: the hunk's own
numbers count index lines where its section diffs against the index,
so they are mapped through the other section's hunks."
  (let* ((body (plist-get data :body))
         (selected (or (plist-get data :selected) (cons 0 (1- (length body)))))
         (old (plist-get data :from-start))
         (new (plist-get data :to-start))
         old-lines new-lines diff (index 0))
    (dolist (line body)
      (let ((mark (and (> (length line) 0) (aref line 0)))
            (in (<= (car selected) index (cdr selected))))
        (when in (push line diff))
        (when (memq mark '(?\s ?-))
          (when in (push old old-lines))
          (cl-incf old))
        (when (memq mark '(?\s ?+))
          (when in (push new new-lines))
          (cl-incf new)))
      (cl-incf index))
    (let* ((old-side (or (eq (plist-get data :status) 'deleted)
                         (and old-lines
                              (not (seq-some (lambda (line) (memq (aref line 0) '(?\s ?+)))
                                             (seq-filter (lambda (line) (> (length line) 0))
                                                         diff))))))
           (lines (if old-side old-lines new-lines))
           (range (and lines (cons (apply #'min lines) (apply #'max lines))))
           (staged (eq (plist-get data :section) 'staged)))
      (unless range
        (user-error "No line of the file is selected"))
      (list :origin origin
            :side (if old-side 'old 'new)
            :file (if old-side
                      (or (plist-get data :old-file) (plist-get data :file))
                    (plist-get data :file))
            :old-file (plist-get data :old-file)
            :status (plist-get data :status)
            :lines (cond ((and old-side (not staged))
                          (reviewnator-notes--map-range
                           range (plist-get data :staged-hunks) t))
                         ((and (not old-side) staged)
                          (reviewnator-notes--map-range
                           range (plist-get data :unstaged-hunks) nil))
                         (t range))
            :diff (concat (string-join (nreverse diff) "\n") "\n")))))

(cl-defmethod reviewnator-notes-location ((_origin (eql stock-hunk)) data)
  "Return the place of a note on every line of the stock hunk of DATA.
See `reviewnator-notes--stock-location'."
  (reviewnator-notes--stock-location 'stock-hunk (plist-put (copy-sequence data) :selected nil)))

(cl-defmethod reviewnator-notes-location ((_origin (eql stock-region)) data)
  "Return the place of a note on the selected lines of the stock hunk of DATA.
See `reviewnator-notes--stock-location'."
  (reviewnator-notes--stock-location 'stock-region data))

(defun reviewnator-notes--difftastic-location (origin data)
  "Return the place of a note of ORIGIN on the difftastic chunk of DATA.
DATA has, besides the common keys of `reviewnator-notes-location':

- :section, `unstaged' (\"To review\") or `staged' (\"Reviewed\");
- :old-lines and :new-lines, the old-side and new-side line numbers of
  the rows of the chunk, or of the rows in the region, as difftastic
  shows them in its gutters;
- :staged-hunks and :unstaged-hunks, as for a stock hunk (see
  `reviewnator-notes--stock-location').

The lines are those of the new side, unless the rows have no new-side
line (only removed lines) or the file is deleted.  They are mapped to
the worktree (new side) or `HEAD' (old side) as for a stock hunk."
  (let* ((old-lines (plist-get data :old-lines))
         (new-lines (plist-get data :new-lines))
         (old-side (or (eq (plist-get data :status) 'deleted) (null new-lines)))
         (lines (if old-side old-lines new-lines))
         (range (and lines (cons (apply #'min lines) (apply #'max lines))))
         (staged (eq (plist-get data :section) 'staged)))
    (unless range
      (user-error "No line of the file is selected"))
    (list :origin origin
          :side (if old-side 'old 'new)
          :file (if old-side
                    (or (plist-get data :old-file) (plist-get data :file))
                  (plist-get data :file))
          :old-file (plist-get data :old-file)
          :status (plist-get data :status)
          :lines (cond ((and old-side (not staged))
                        (reviewnator-notes--map-range
                         range (plist-get data :staged-hunks) t))
                       ((and (not old-side) staged)
                        (reviewnator-notes--map-range
                         range (plist-get data :unstaged-hunks) nil))
                       (t range))
          :diff nil)))

(cl-defmethod reviewnator-notes-location ((_origin (eql difftastic-chunk)) data)
  "Return the place of a note on the rows of the difftastic chunk of DATA.
See `reviewnator-notes--difftastic-location'."
  (reviewnator-notes--difftastic-location 'difftastic-chunk data))

(cl-defmethod reviewnator-notes-location ((_origin (eql difftastic-region)) data)
  "Return the place of a note on the selected rows of the difftastic chunk of DATA.
See `reviewnator-notes--difftastic-location'."
  (reviewnator-notes--difftastic-location 'difftastic-region data))

(defun reviewnator-notes--source-location (origin data)
  "Return the place of a note of ORIGIN on lines of a source file.
DATA has, besides the common keys of `reviewnator-notes-location',
:first-line and :last-line, the lines where the region (or point)
starts and ends, and :end-bol, non-nil when the region ends at the
start of :last-line, so that line is not part of it.  A source file is
the file of the review worktree, so the lines are on the new side, as
in the worktree."
  (let* ((first (plist-get data :first-line))
         (last (if (and (plist-get data :end-bol) (> (plist-get data :last-line) first))
                   (1- (plist-get data :last-line))
                 (plist-get data :last-line))))
    (list :origin origin
          :side 'new
          :file (plist-get data :file)
          :old-file (plist-get data :old-file)
          :status (plist-get data :status)
          :lines (cons first last)
          :diff nil)))

(cl-defmethod reviewnator-notes-location ((_origin (eql source-region)) data)
  "Return the place of a note on the region's lines in a source file.
See `reviewnator-notes--source-location' for DATA."
  (reviewnator-notes--source-location 'source-region data))

(cl-defmethod reviewnator-notes-location ((_origin (eql source-line)) data)
  "Return the place of a note on the current line of a source file.
See `reviewnator-notes--source-location' for DATA."
  (reviewnator-notes--source-location 'source-line data))

(defun reviewnator-notes-hunk-lines (notes data)
  "Return which body lines of a stock hunk each of NOTES points at.
DATA is the data of the hunk, as for `reviewnator-notes--stock-location'
\(:selected is ignored).  The value is a list of (ID FIRST LAST), one per
note that points at a line of the hunk, in the order of NOTES: ID is
the note's id, FIRST and LAST the 0-based indexes in :body of its first
and last line there.  A new-side note matches the new lines of the file
:file, an old-side note the old lines of :old-file (or :file).  Note
lines count as in the worktree (new side) or `HEAD' (old side), so the
hunk's index line numbers are mapped as for a note written on it.  Notes
on the whole file match no line.  This function is pure."
  (let* ((staged (eq (plist-get data :section) 'staged))
         (old (plist-get data :from-start))
         (new (plist-get data :to-start))
         (index 0)
         rows)
    ;; Each row is (INDEX OLD-LINE NEW-LINE), nil for a side it is not on.
    (dolist (line (plist-get data :body))
      (let ((mark (and (> (length line) 0) (aref line 0))))
        (when (memq mark '(?\s ?- ?+))
          (push (list index
                      (when (memq mark '(?\s ?-))
                        (if staged
                            old
                          (reviewnator-notes--map-line (plist-get data :staged-hunks) old t)))
                      (when (memq mark '(?\s ?+))
                        (if staged
                            (reviewnator-notes--map-line (plist-get data :unstaged-hunks) new)
                          new)))
                rows))
        (when (memq mark '(?\s ?-)) (cl-incf old))
        (when (memq mark '(?\s ?+)) (cl-incf new)))
      (cl-incf index))
    (setq rows (nreverse rows))
    (delq nil
          (mapcar
           (lambda (note)
             (let* ((lines (plist-get note :lines))
                    (old-side (eq (plist-get note :side) 'old))
                    (file (if old-side
                              (or (plist-get data :old-file) (plist-get data :file))
                            (plist-get data :file)))
                    (hits (and lines
                               (equal (plist-get note :file) file)
                               (seq-filter
                                (lambda (row)
                                  (let ((number (if old-side (nth 1 row) (nth 2 row))))
                                    (and number (<= (car lines) number (cdr lines)))))
                                rows))))
               (when hits
                 (list (plist-get note :id) (caar hits) (car (car (last hits)))))))
           notes))))

(defun reviewnator-notes-place (note)
  "Return a short label of the place NOTE points at, as `a.clj:3-7'.
A General note gives `Pull request', a Description note `Description'."
  (let ((lines (plist-get note :lines)))
    (pcase (reviewnator-notes-kind note)
      ('general "Pull request")
      ('description "Description")
      (_ (if (not lines)
             (format "%s (whole file)" (plist-get note :file))
           (format "%s:%s%s"
                   (plist-get note :file)
                   (if (eq (plist-get note :side) 'old) "old " "")
                   (if (= (car lines) (cdr lines))
                       (car lines)
                     (format "%d-%d" (car lines) (cdr lines)))))))))

(defun reviewnator-notes-quote-lines (quote prefix)
  "Return the lines of QUOTE, each after PREFIX, joined by newlines.
Newlines at the end of QUOTE go.  A blank line gets PREFIX without its
trailing spaces, so no line ends in a space."
  (mapconcat (lambda (line)
               (if (string-empty-p line)
                   (string-trim-right prefix)
                 (concat prefix line)))
             (split-string (string-trim-right quote "\n+") "\n")
             "\n"))

;;;; The code of a note

(defun reviewnator-notes--lines-of (text range)
  "Return the lines RANGE, (FIRST . LAST), of TEXT, each ending in a newline."
  (with-temp-buffer
    (insert text)
    (goto-char (point-min))
    (forward-line (1- (car range)))
    (let ((start (point)))
      (forward-line (1+ (- (cdr range) (car range))))
      (let ((code (buffer-substring-no-properties start (point))))
        (if (string-suffix-p "\n" code) code (concat code "\n"))))))

(defun reviewnator-notes-code (worktree location)
  "Return the code that LOCATION points at in the review worktree WORKTREE.
LOCATION is a plist as `reviewnator-notes-location' returns.  New-side
lines come from the file in WORKTREE, old-side lines from `HEAD', the
merge-base.  Return nil for a whole-file note."
  (when-let* ((range (plist-get location :lines)))
    (let ((file (plist-get location :file)))
      (reviewnator-notes--lines-of
       (if (eq (plist-get location :side) 'old)
           (let ((result (reviewnator-git-run worktree "show" (concat "HEAD:" file))))
             (unless (reviewnator-git-result-ok-p result)
               (user-error "Cannot read %s from HEAD: %s" file
                           (string-trim (plist-get result :err))))
             (plist-get result :out))
         (with-temp-buffer
           (let ((coding-system-for-read 'utf-8-unix))
             (insert-file-contents (expand-file-name file worktree)))
           (buffer-string)))
       range))))

;;;; Notes under the code

(defun reviewnator-notes--set-show-under-code (symbol value)
  "Set SYMBOL to VALUE and redraw the notes under the code of every review."
  (set-default symbol value)
  (run-hook-with-args 'reviewnator-notes-change-functions nil))

(defcustom reviewnator-show-notes-under-code nil
  "Whether the unsent review notes show under the code they apply to.
When non-nil, the lines of each unsent note are highlighted and its
instruction shows under them, in stock diff hunks of the review status
buffer and in source files of the review worktree.  In a source file,
`C-c r e' and `C-c r k' then act on the note under point.
Set it with `customize-set-variable' or `setopt', so open buffers follow."
  :type 'boolean
  :group 'reviewnator
  :initialize #'custom-initialize-default
  :set #'reviewnator-notes--set-show-under-code)

(defface reviewnator-note-lines
  '((t :inherit highlight :extend t))
  "Face of the lines that an unsent review note points at."
  :group 'reviewnator)

(defface reviewnator-note-text
  '((t :inherit font-lock-doc-face :slant italic))
  "Face of the instruction of a review note shown under its lines."
  :group 'reviewnator)

(defvar-local reviewnator-notes--overlays nil
  "Overlays of the review notes shown under the code in this buffer.")

(defun reviewnator-notes-clear-overlays ()
  "Remove the review notes shown under the code in this buffer."
  (mapc #'delete-overlay reviewnator-notes--overlays)
  (setq reviewnator-notes--overlays nil))

(defun reviewnator-notes-under-text (note)
  "Return the text shown under the lines of NOTE: its instruction, indented."
  (concat (propertize "\n" 'face 'reviewnator-note-lines)
          (propertize (concat "  ✎ "
                              (string-join (split-string (string-trim-right
                                                          (plist-get note :instruction))
                                                         "\n")
                                           "\n    "))
                      'face 'reviewnator-note-text)))

(defun reviewnator-notes-add-overlays (start end note)
  "Highlight START to END in this buffer for NOTE and show it under END.
END is the end of the last line of NOTE.  Both overlays have the
property `reviewnator-note', the id of NOTE."
  (let ((lines (make-overlay start end nil nil t))
        (text (make-overlay end end)))
    (overlay-put lines 'face 'reviewnator-note-lines)
    (overlay-put lines 'reviewnator-note (plist-get note :id))
    (overlay-put text 'reviewnator-note (plist-get note :id))
    (overlay-put text 'after-string (reviewnator-notes-under-text note))
    (push lines reviewnator-notes--overlays)
    (push text reviewnator-notes--overlays)))

(defun reviewnator-notes-ids-at-line ()
  "Return the ids of the notes shown under the code on the line at point."
  (delete-dups
   (delq nil (mapcar (lambda (overlay) (overlay-get overlay 'reviewnator-note))
                     (overlays-in (line-beginning-position)
                                  (min (point-max) (1+ (line-end-position))))))))

;;;; The compose buffer

(defconst reviewnator-notes-compose-buffer-name "*reviewnator note*"
  "Name of the buffer in which the instruction of a note is typed.")

(defvar-local reviewnator-notes--compose-start nil
  "Marker at the start of the instruction in the compose buffer.")

(defvar-local reviewnator-notes--compose-on-save nil
  "Function called with the instruction when the compose buffer is saved.")

(defvar-keymap reviewnator-notes-compose-mode-map
  :doc "Keys of the compose buffer of a review note."
  "C-c C-c" #'reviewnator-notes-compose-save
  "C-c C-k" #'reviewnator-notes-compose-cancel)

(define-minor-mode reviewnator-notes-compose-mode
  "Compose buffer of a review note.
Type the instruction for the agent below the header.

\\{reviewnator-notes-compose-mode-map}"
  :lighter " Note")

(defun reviewnator-notes--compose-header (place code)
  "Return the read-only header of a compose buffer for PLACE and CODE."
  (concat
   (propertize (format "Note on %s\n" place) 'font-lock-face 'bold 'face 'bold)
   (when code
     (propertize (mapconcat (lambda (line) (concat "  │ " line))
                            (split-string (string-trim-right code "\n+") "\n")
                            "\n")
                 'font-lock-face 'shadow 'face 'shadow))
   (when code "\n")
   (propertize "\nInstruction for the agent:" 'font-lock-face 'shadow 'face 'shadow)))

(defun reviewnator-notes-compose (place code instruction on-save)
  "Open the compose buffer of a note on PLACE that shows CODE.
INSTRUCTION is the text to start with, or nil.  When the buffer is
saved with \\<reviewnator-notes-compose-mode-map>\\[reviewnator-notes-compose-save], \
ON-SAVE is called with the instruction, trimmed.
The buffer opens at the bottom of the frame, in `markdown-mode', or in
`text-mode' without it.  Return the buffer."
  (let ((buffer (get-buffer-create reviewnator-notes-compose-buffer-name))
        (directory default-directory))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer))
      (if (require 'markdown-mode nil t)
          (markdown-mode)
        (text-mode))
      (reviewnator-notes-compose-mode 1)
      (setq default-directory directory)
      ;; `markdown-mode' lets font-lock manage `rear-nonsticky', so the first
      ;; fontification would remove it from the header, and text typed right
      ;; after the header would inherit `read-only'.  Keep the property
      ;; here, and put a writable newline after the header as well.
      (font-lock-set-defaults)
      (setq-local font-lock-extra-managed-props
                  (remq 'rear-nonsticky font-lock-extra-managed-props))
      (let ((inhibit-read-only t))
        (insert (propertize (reviewnator-notes--compose-header place code)
                            'read-only t 'front-sticky '(read-only)
                            'rear-nonsticky '(read-only)))
        (insert "\n"))
      (setq reviewnator-notes--compose-start (point-marker))
      (insert (or instruction ""))
      (set-buffer-modified-p nil)
      (setq reviewnator-notes--compose-on-save on-save)
      (setq header-line-format
            (substitute-command-keys
             (concat "Review note · \\<reviewnator-notes-compose-mode-map>"
                     "\\[reviewnator-notes-compose-save] save · "
                     "\\[reviewnator-notes-compose-cancel] cancel"))))
    (pop-to-buffer buffer '((display-buffer-at-bottom) (window-height . 0.3)))
    buffer))

(defun reviewnator-notes-compose-save ()
  "Save the note of this compose buffer and close the buffer."
  (interactive)
  (let ((instruction (string-trim (buffer-substring-no-properties
                                   reviewnator-notes--compose-start (point-max))))
        (on-save reviewnator-notes--compose-on-save))
    (when (string-empty-p instruction)
      (user-error "The instruction is empty"))
    (quit-window t)
    (funcall on-save instruction)))

(defun reviewnator-notes-compose-cancel ()
  "Close this compose buffer without saving the note."
  (interactive)
  (quit-window t)
  (message "Note not saved"))

;;;; The batch text

(defconst reviewnator-notes-batch-instruction
  (concat "Fix each note below in the worktree that has branch `%b` checked out. "
          "Line numbers are those of %n. If the file changed since, find the code by "
          "its text; `git diff %c -- <file>` shows what moved. If you disagree with "
          "a note, say why instead of changing the code. Commit the fixes the way "
          "this branch does it, push, and reply with one line per note.")
  "The standing instruction to the agent that follows the header of a batch.
It is a `format-spec' template: %b is the source branch, %n names the
commit that line numbers belong to, and %c is that commit's short hash,
or <commit> when the notes were written on different commits.")

(defconst reviewnator-notes-batch-without-file-instruction
  (concat "A note headed \"Pull request\" or \"Description\" is about the pull request "
          "itself, not a file: when it asks for a new title or description, give the new "
          "text after your line for that note.")
  "The sentence of the standing instruction for notes without a file.
It follows `reviewnator-notes-batch-instruction' only when the batch
holds a General note or a Description note.")

(defconst reviewnator-notes-batch-fill-column 91
  "Width at which the standing instruction of a batch is wrapped.")

(defconst reviewnator-notes-batch-hash-length 12
  "Number of characters of a commit hash in the text of a batch.")

(defconst reviewnator-notes-batch-languages
  '(("clj" . "clojure") ("cljs" . "clojure") ("cljc" . "clojure") ("edn" . "clojure")
    ("bb" . "clojure") ("el" . "emacs-lisp") ("js" . "javascript") ("jsx" . "jsx")
    ("ts" . "typescript") ("tsx" . "tsx") ("py" . "python") ("rb" . "ruby")
    ("sh" . "bash") ("md" . "markdown") ("yml" . "yaml") ("sql" . "sql"))
  "Alist from a file extension to the language of a code fence.
Another extension is its own language.")

(defun reviewnator-notes--short-hash (commit)
  "Return the first characters of the hash COMMIT, or nil when it is nil."
  (and commit (substring commit 0 (min (length commit) reviewnator-notes-batch-hash-length))))

(defun reviewnator-notes--path< (a b)
  "Return non-nil when path A sorts before path B in git's path order.
Git compares the bytes of the paths."
  (string< (encode-coding-string a 'utf-8) (encode-coding-string b 'utf-8)))

(defun reviewnator-notes-batch-sort (notes)
  "Return NOTES in the order of a batch.
General notes come first, then Description notes, each kind in the
order it was written (by :id).  Notes on files follow, sorted by file
in git's path order, then by first line, a note on the whole file first
in its file.  Notes on files at the same place keep their order."
  (let ((of-kind (lambda (kind)
                   (seq-filter (lambda (note) (eq (reviewnator-notes-kind note) kind)) notes)))
        (by-id (lambda (a b) (< (plist-get a :id) (plist-get b :id)))))
    (append
     (seq-sort by-id (funcall of-kind 'general))
     (seq-sort by-id (funcall of-kind 'description))
     (seq-sort (lambda (a b)
                 (let ((file-a (plist-get a :file)) (file-b (plist-get b :file))
                       (line-a (car (plist-get a :lines))) (line-b (car (plist-get b :lines))))
                   (cond ((not (equal file-a file-b)) (reviewnator-notes--path< file-a file-b))
                         ((not line-b) nil)
                         ((not line-a) t)
                         (t (< line-a line-b)))))
               (funcall of-kind 'file)))))

(defun reviewnator-notes--wrap (text width)
  "Return TEXT, one paragraph, with its words wrapped at WIDTH columns."
  (let (lines line)
    (dolist (word (split-string text " " t))
      (if (and line (> (+ (length line) 1 (length word)) width))
          (progn (push line lines) (setq line word))
        (setq line (if line (concat line " " word) word))))
    (when line (push line lines))
    (string-join (nreverse lines) "\n")))

(defun reviewnator-notes--some-outdated-p (notes)
  "Return non-nil when a note on a file of NOTES is an Outdated note.
Only the heading of an Outdated note names a commit after `@'; the
other notes were carried to the reviewed commit.  Notes without a file
have no line numbers, so they do not count."
  (seq-some (lambda (note)
              (and (reviewnator-notes-on-file-p note) (plist-get note :outdated)))
            notes))

(defun reviewnator-notes--batch-header (facts mixed without-file)
  "Return the header of a batch for the review FACTS.
MIXED is non-nil when an Outdated note names its own commit after `@'.
WITHOUT-FILE is non-nil when a note has no file: the standing
instruction then ends with `reviewnator-notes-batch-without-file-instruction'."
  (concat
   (format "## Review of PR #%s: %s\n\n%s\nBranch: `%s`\nReviewed commit: `%s`%s\n"
           (plist-get facts :id) (plist-get facts :title) (plist-get facts :link)
           (plist-get facts :source)
           (reviewnator-notes--short-hash (plist-get facts :commit))
           (if-let* ((base (plist-get facts :merge-base)))
               (format " (merge-base `%s`)" (reviewnator-notes--short-hash base))
             ""))
   (when mixed
     "Line numbers belong to the commit that each note names after \"@\".\n")
   "\n"
   (reviewnator-notes--wrap
    (concat
     (format-spec reviewnator-notes-batch-instruction
                  `((?b . ,(plist-get facts :source))
                    (?n . ,(if mixed
                               "the commit named on each note"
                             "the reviewed commit"))
                    (?c . ,(if mixed
                               "<commit>"
                             (reviewnator-notes--short-hash (plist-get facts :commit))))))
     (when without-file
       (concat " " reviewnator-notes-batch-without-file-instruction)))
    reviewnator-notes-batch-fill-column)
   "\n"))

(defun reviewnator-notes--heading-suffix (note)
  "Return the suffix of the batch heading of NOTE, or nil when none applies."
  (cond ((plist-get note :lines)
         (when (eq (plist-get note :side) 'old) "(old side, removed lines)"))
        ((eq (plist-get note :status) 'deleted) "(whole file, deleted)")
        ((and (eq (plist-get note :status) 'renamed) (plist-get note :old-file))
         (format "(whole file, renamed from %s)" (plist-get note :old-file)))
        (t "(whole file)")))

(defun reviewnator-notes--lines-label (lines)
  "Return the label of LINES, (FIRST . LAST): `L42', or `L42-47'."
  (if (= (car lines) (cdr lines))
      (format "L%d" (car lines))
    (format "L%d-%d" (car lines) (cdr lines))))

(defun reviewnator-notes--batch-heading (number note facts)
  "Return the batch heading of NOTE, numbered NUMBER.
FACTS are the review facts.  An Outdated note names its commit after
`@'; the other notes were carried to the reviewed commit.  A note
without a file is headed by its place alone (see
`reviewnator-notes-place')."
  (if (not (reviewnator-notes-on-file-p note))
      (format "### %d. %s" number (reviewnator-notes-place note))
    (let ((lines (plist-get note :lines))
          (commit (or (plist-get note :commit) (plist-get facts :commit))))
      (string-join
       (delq nil
             (list (format "### %d. `%s`" number (plist-get note :file))
                   (when lines (reviewnator-notes--lines-label lines))
                   (reviewnator-notes--heading-suffix note)
                   (when (plist-get note :outdated)
                     (format "@ `%s`" (reviewnator-notes--short-hash commit)))))
       " "))))

(defun reviewnator-notes--fence (code)
  "Return the fence for a code block of CODE: three backticks, or more.
The fence is longer than every run of backticks in CODE."
  (let ((longest 2) (start 0))
    (while (string-match "`+" code start)
      (setq longest (max longest (- (match-end 0) (match-beginning 0)))
            start (match-end 0)))
    (make-string (1+ longest) ?`)))

(defun reviewnator-notes--language (file)
  "Return the language of a code fence for FILE, or the empty string."
  (let ((extension (file-name-extension file)))
    (if (not extension)
        ""
      (or (cdr (assoc (downcase extension) reviewnator-notes-batch-languages))
          (downcase extension)))))

(defun reviewnator-notes--code-block (note)
  "Return the code block of NOTE, or nil for a note on the whole file.
It is a diff block of :diff when NOTE has it, else a block of :code
fenced with the language of the file."
  (when (plist-get note :lines)
    (let* ((diff (plist-get note :diff))
           (code (or diff (plist-get note :code) ""))
           (fence (reviewnator-notes--fence code)))
      (concat fence (if diff "diff" (reviewnator-notes--language (plist-get note :file))) "\n"
              code (if (string-suffix-p "\n" code) "" "\n")
              fence "\n"))))

(defun reviewnator-notes--quote-block (note)
  "Return the quote of the Description NOTE as a Markdown block quote, or nil.
Each line gets `> ', a blank line `>' alone."
  (when-let* ((quote (reviewnator-notes-quote note)))
    (concat (reviewnator-notes-quote-lines quote "> ") "\n")))

(defun reviewnator-notes-batch-text (facts notes)
  "Return the text of a batch of NOTES, as plain Markdown.
FACTS is a plist of the review: :id, :title, :link, :source (the source
branch), :commit (the reviewed commit) and :merge-base, full hashes.
NOTES are note plists; they are put in the order of
`reviewnator-notes-batch-sort' and numbered from 1.  The heading of an
Outdated note names its commit after `@', and then the header says
that line numbers belong to that commit.  A Description note quotes its
passage before its instruction.  Paths are repository-relative; no
worktree path appears.  This function is pure."
  (let ((mixed (reviewnator-notes--some-outdated-p notes))
        (without-file (seq-remove #'reviewnator-notes-on-file-p notes))
        (number 0))
    (concat
     (reviewnator-notes--batch-header facts mixed without-file)
     (mapconcat
      (lambda (note)
        (concat "\n" (reviewnator-notes--batch-heading (cl-incf number) note facts) "\n\n"
                (when-let* ((block (or (reviewnator-notes--quote-block note)
                                       (reviewnator-notes--code-block note))))
                  (concat block "\n"))
                (string-trim-right (plist-get note :instruction) "\n+") "\n"))
      (reviewnator-notes-batch-sort notes)
      ""))))

;;;; A note as a comment on the code host

;; A posted note becomes one comment.  Its neutral place is one of:
;;   nil                                    the pull request itself
;;   (:file F)                              the whole file F
;;   (:file F :side SIDE :first N :last M)  lines N to M of F on SIDE,
;;                                          `new' or `old'
;; Each code host translates a neutral place to its own request.

(defun reviewnator-notes--outdated-header (note)
  "Return the quote header of the Outdated NOTE, with its old code.
It reads ``On `<file>` L42-47 at `<short hash>` (the code has changed
since):'', then the note's :code in a block fenced with the language of
its file, when it has code."
  (let ((lines (plist-get note :lines))
        (file (plist-get note :file))
        (code (plist-get note :code)))
    (concat
     (format "On `%s`" file)
     (when lines (concat " " (reviewnator-notes--lines-label lines)))
     (when-let* ((hash (reviewnator-notes--short-hash (plist-get note :commit))))
       (format " at `%s`" hash))
     " (the code has changed since):\n"
     (when code
       (let ((fence (reviewnator-notes--fence code)))
         (concat "\n" fence (reviewnator-notes--language file) "\n"
                 code (if (string-suffix-p "\n" code) "" "\n")
                 fence "\n"))))))

(defun reviewnator-notes--comment-file (note)
  "Return the path a comment of NOTE is on: the old path of a deleted file."
  (if (eq (plist-get note :status) 'deleted)
      (or (plist-get note :old-file) (plist-get note :file))
    (plist-get note :file)))

(defun reviewnator-notes-in-hunks-p (lines side hunks)
  "Return non-nil when one of HUNKS holds all of LINES on SIDE.
LINES is (FIRST . LAST); SIDE is `new' or `old'.  HUNKS are ranges of
`reviewnator-notes-parse-hunks', of a diff with context lines: the lines
a code host shows, and can put an inline comment on.  This function is
pure."
  (seq-some (lambda (hunk)
              (pcase-let ((`(,start ,count) (if (eq side 'old) hunk (last hunk 2))))
                (and (<= start (car lines))
                     (<= (cdr lines) (+ start count -1)))))
            hunks))

(defun reviewnator-notes--outside-diff-p (note hunks)
  "Return non-nil when NOTE is on lines that no hunk of HUNKS holds.
Only a note on lines that is not outdated can be outside the diff."
  (let ((lines (plist-get note :lines)))
    (and (reviewnator-notes-on-file-p note)
         (not (plist-get note :outdated))
         lines
         (not (reviewnator-notes-in-hunks-p
               lines (if (eq (plist-get note :side) 'old) 'old 'new) hunks)))))

(defun reviewnator-notes--code-quote (note)
  "Return the quote of the code of NOTE, as a copied region in a chat.
It reads ``<file>` L20-22:', then the note's :code in a block fenced
with the language of its file."
  (let* ((file (reviewnator-notes--comment-file note))
         (code (or (plist-get note :code) ""))
         (fence (reviewnator-notes--fence code)))
    (concat (format "`%s` %s:\n" file (reviewnator-notes--lines-label (plist-get note :lines)))
            fence (reviewnator-notes--language file) "\n"
            code (if (string-suffix-p "\n" code) "" "\n")
            fence "\n")))

(defun reviewnator-notes-comment-place (note changed &optional hunks)
  "Return the neutral place of the comment of NOTE.
CHANGED is non-nil when the pull request still changes the file of an
Outdated note; it is ignored for other notes.  HUNKS are the ranges of
the pull request's diff of the note's file, with context lines (see
`reviewnator-notes-in-hunks-p').  A General or Description note, and an
Outdated note whose file is no longer changed, give nil.  Another
Outdated note, a note on a whole file, and a note on lines outside
HUNKS give (:file F); a deleted file gives its old path.  A note on
lines inside a hunk gives (:file F :side SIDE :first N :last M).  This
function is pure."
  (let ((lines (plist-get note :lines))
        (file (reviewnator-notes--comment-file note)))
    (cond ((not (reviewnator-notes-on-file-p note)) nil)
          ((plist-get note :outdated) (and changed (list :file file)))
          ((not lines) (list :file file))
          ((reviewnator-notes--outside-diff-p note hunks) (list :file file))
          (t (list :file file :side (if (eq (plist-get note :side) 'old) 'old 'new)
                   :first (car lines) :last (cdr lines))))))

(defun reviewnator-notes-comment (note changed &optional hunks)
  "Return the comment that posts NOTE, as (:place PLACE :body BODY).
PLACE is the neutral place of `reviewnator-notes-comment-place', with
CHANGED and HUNKS as there.  BODY is the instruction verbatim, trailing
newlines trimmed.  A Description note's quote comes first, as a
Markdown block quote, then a blank line.  An Outdated note starts with
the quote header of the code it was about.  A note on lines outside
HUNKS starts with its code, quoted with its path and lines, then a
blank line.  There is no header, number or code block otherwise: the code
host shows the code.  This function is pure."
  (let ((instruction (string-trim-right (plist-get note :instruction) "\n+")))
    (list :place (reviewnator-notes-comment-place note changed hunks)
          :body (cond ((reviewnator-notes-quote note)
                       (concat (reviewnator-notes--quote-block note) "\n" instruction))
                      ((and (reviewnator-notes-on-file-p note) (plist-get note :outdated))
                       (concat (reviewnator-notes--outdated-header note) "\n" instruction))
                      ((reviewnator-notes--outside-diff-p note hunks)
                       (concat (reviewnator-notes--code-quote note) "\n" instruction))
                      (t instruction)))))

;;;; Sent marks

(defun reviewnator-notes-next-batch (git-dir)
  "Count up :batch-counter in `reviewnator.eld' of GIT-DIR and return it.
The counter is the last batch number used, so a number is never used
twice, even after notes are deleted."
  (let* ((file (reviewnator-git-state-file-in git-dir))
         (state (and (file-exists-p file) (reviewnator-git-read-state file)))
         (batch (1+ (or (plist-get state :batch-counter) 0))))
    (reviewnator-git-write-state file (plist-put (copy-sequence state) :batch-counter batch))
    batch))

(defun reviewnator-notes-mark-sent (git-dir ids target target-title &optional time)
  "Mark the notes IDS of the review of GIT-DIR as sent in one new batch.
IDS are the note ids in batch order; the note with the Kth id gets
number K.  TARGET is the id of the target chat, or `copied' for Copy as
Markdown, and TARGET-TITLE the text that names it.  TIME is the time of
the send, now by default.  Each note gets
:sent (:batch N :number K :time ISO :target TARGET :target-title
TARGET-TITLE), replacing an earlier mark.  An id whose note is gone is
skipped.  N comes from :batch-counter in `reviewnator.eld', counted up
first.  Return N."
  (let ((batch (reviewnator-notes-next-batch git-dir))
        (stamp (format-time-string "%FT%T%:z" time)))
    (reviewnator-notes-update
     git-dir
     (lambda (notes)
       (reviewnator-notes--put
        notes :notes
        (mapcar (lambda (note)
                  (if-let* ((position (seq-position ids (plist-get note :id))))
                      (plist-put (copy-sequence note) :sent
                                 (list :batch batch :number (1+ position) :time stamp
                                       :target target :target-title target-title))
                    note))
                (plist-get notes :notes)))))
    batch))

(defun reviewnator-notes-mark-one-sent (git-dir id sent)
  "Give the note ID of the review of GIT-DIR the sent mark SENT.
SENT is the plist of a :sent mark.  A note posted to a code host gets
\(:batch N :number K :time ISO :target HOST :target-title TITLE
:comment-id ID :comment-link LINK :pending PENDING); its batch number
comes from `reviewnator-notes-next-batch'.  Nothing happens when the note
is gone."
  (reviewnator-notes-update
   git-dir
   (lambda (notes)
     (reviewnator-notes--put
      notes :notes
      (mapcar (lambda (note)
                (if (eql (plist-get note :id) id)
                    (plist-put (copy-sequence note) :sent sent)
                  note))
              (plist-get notes :notes))))))

(defun reviewnator-notes-mark-drafts-published (git-dir)
  "Mark the draft comments of the review of GIT-DIR as published.
Each note whose sent mark has :pending t gets :pending nil; the rest
of its mark stays.  A verdict that publishes the drafts calls this."
  (reviewnator-notes-update
   git-dir
   (lambda (notes)
     (reviewnator-notes--put
      notes :notes
      (mapcar (lambda (note)
                (let ((sent (plist-get note :sent)))
                  (if (plist-get sent :pending)
                      (plist-put (copy-sequence note) :sent
                                 (plist-put (copy-sequence sent) :pending nil))
                    note)))
              (plist-get notes :notes))))))

(defun reviewnator-notes-posted-p (note)
  "Return non-nil when NOTE was posted as a comment on a code host.
Its sent mark then has :comment-id.  A note sent to a chat or copied as
Markdown, and an unsent note, give nil."
  (plist-get (plist-get note :sent) :comment-id))

;;;; Sent notes and reopen

(defun reviewnator-notes-sent-batches (notes)
  "Return the sent notes of NOTES grouped by batch, newest batch first.
NOTES is the plist of `reviewnator-notes-read'.  Each batch is a plist
\(:batch N :time ISO :target TARGET :target-title TITLE :notes NOTES),
the fields of the :sent mark of its notes, and NOTES in batch order (by
their :number).  Return nil when no note was sent."
  (let (batches)
    (dolist (note (plist-get notes :notes))
      (when-let* ((sent (plist-get note :sent)))
        (let* ((number (plist-get sent :batch))
               (batch (assq number batches)))
          (if batch
              (push note (cdr batch))
            (push (list number note) batches)))))
    (mapcar (lambda (batch)
              (let ((sent (plist-get (cadr batch) :sent)))
                (list :batch (car batch)
                      :time (plist-get sent :time)
                      :target (plist-get sent :target)
                      :target-title (plist-get sent :target-title)
                      :notes (sort (cdr batch)
                                   (lambda (a b)
                                     (< (or (plist-get (plist-get a :sent) :number) 0)
                                        (or (plist-get (plist-get b :sent) :number) 0)))))))
            (sort batches (lambda (a b) (> (car a) (car b)))))))

(defun reviewnator-notes-reopened (note)
  "Return a copy of NOTE without its :sent mark.  Its :commit stays."
  (reviewnator-git-plist-remove note :sent))

(defun reviewnator-notes-reopen (git-dir id)
  "Reopen the sent note with ID among the notes of GIT-DIR.
The note loses its :sent mark, so the next batch holds it again, and
is carried from its :commit to the reviewed commit, so it may become
outdated (see `reviewnator-notes-carry-reopened')."
  (when-let* ((note (reviewnator-notes-get git-dir id)))
    (reviewnator-notes-replace git-dir (reviewnator-notes-carry-reopened
                                      git-dir (reviewnator-notes-reopened note)))))

;;;; Notes across a refresh

;; At a refresh and at a restart, the lines of each unsent note on a file
;; move with the code to the new reviewed commit.  A note on the new side
;; moves through the diff of its file from its :commit to the new tip; a
;; note on the old side through the diff between the old and the new
;; merge-base.  Renames are followed.  Before a refresh carries notes, it
;; stores their old places in `reviewnator.eld' as `:previous-note-places',
;; so that undo can put them back.

(defconst reviewnator-notes-place-keys '(:file :lines :commit :outdated)
  "Keys of a note that carrying it to a new reviewed commit may change.")

(defun reviewnator-notes--renames (directory from to)
  "Return the renames from commit FROM to commit TO in DIRECTORY.
The value is an alist (OLD-PATH . NEW-PATH)."
  (let ((fields (split-string (reviewnator-git-string directory "diff" "--no-ext-diff" "-M"
                                                    "--name-status" "-z" from to)
                              "\0" t))
        renames)
    (while fields
      (if (string-prefix-p "R" (pop fields))
          (push (cons (pop fields) (pop fields)) renames)
        (pop fields)))
    (nreverse renames)))

(defun reviewnator-notes-map-place (directory from to file lines &optional renames)
  "Return where FILE and LINES of commit FROM are in commit TO, in DIRECTORY.
LINES is (FIRST . LAST), or nil for the whole file.  RENAMES is the
alist of `reviewnator-notes--renames' for FROM and TO; it is computed
when nil.  The value is a plist (:file NEW-FILE :lines NEW-LINES :hunks
HUNKS :diff DIFF): the path of FILE in TO (it differs after a rename),
LINES mapped through the diff of the file with
`reviewnator-notes--map-range', the ranges of that diff, as
`reviewnator-notes-parse-hunks' returns, and the `-U0' diff itself.  A
line inside a changed range maps to the start of its replacement.
Signal `reviewnator-git-error' when git fails."
  (let* ((target (or (cdr (assoc file (or renames
                                          (reviewnator-notes--renames directory from to))))
                     file))
         (diff (reviewnator-git-string directory "--literal-pathspecs" "diff" "--no-ext-diff"
                                     "--no-color" "-M" "-U0" from to "--"
                                     (delete-dups (list file target))))
         (hunks (reviewnator-notes-parse-hunks diff)))
    (list :file target
          :lines (and lines (reviewnator-notes--map-range lines hunks nil))
          :hunks hunks
          :diff diff)))

(defun reviewnator-notes--overlap-p (lines hunk)
  "Return non-nil when HUNK changes some of LINES, (FIRST . LAST).
HUNK is a range of `reviewnator-notes-parse-hunks'; LINES are on its old
side.  Lines added after line N, with no line removed, change LINES
when N is one of them but not the last."
  (pcase-let ((`(,start ,count . ,_) hunk))
    (if (zerop count)
        (and (<= (car lines) start) (< start (cdr lines)))
      (and (<= start (cdr lines)) (<= (car lines) (+ start count -1))))))

(defun reviewnator-notes-outdated-p (lines diff changed)
  "Return non-nil when a note on LINES is outdated by DIFF.
LINES is (FIRST . LAST), or nil for a note on the whole file.  DIFF is
the `git diff -M -U0' of the note's file from the note's commit, and
CHANGED is non-nil when the pull request still changes the file.  The
note is outdated when a changed range of DIFF overlaps LINES, when DIFF
deletes the file, or when CHANGED is nil.  This function is pure."
  (or (not changed)
      (string-match-p "^deleted file mode " diff)
      (and lines
           (seq-some (lambda (hunk) (reviewnator-notes--overlap-p lines hunk))
                     (reviewnator-notes-parse-hunks diff)))))

(defun reviewnator-notes-carried-p (note tip)
  "Return non-nil when a refresh to the reviewed commit TIP carries NOTE.
That is an unsent note on a file, not outdated, written at a known
commit other than TIP.  Sent notes, General notes, Description notes
and Outdated notes stay."
  (and (reviewnator-notes-on-file-p note)
       (not (plist-get note :sent))
       (not (plist-get note :outdated))
       (plist-get note :commit)
       (not (equal (plist-get note :commit) tip))))

(defun reviewnator-notes-file-changed-p (directory base tip file)
  "Return non-nil when the pull request changes FILE, in DIRECTORY.
BASE is the merge-base and TIP the reviewed commit: FILE is changed
when `git diff --quiet BASE TIP -- FILE' finds a difference.  A note
on a file that the pull request no longer changes is outdated."
  (not (reviewnator-git-success-p directory "--literal-pathspecs" "diff" "--no-ext-diff"
                                "--quiet" base tip "--" file)))

(defun reviewnator-notes-diff-hunks (directory base tip note)
  "Return the hunks of the pull request's diff of NOTE's file, in DIRECTORY.
BASE is the merge-base and TIP the reviewed commit.  The diff has 3
lines of context, as the code host's: `git diff -M -U3 BASE TIP' of
the note's path and its old path.  The value is a list of ranges, as
`reviewnator-notes-parse-hunks' returns.  Signal `reviewnator-git-error'
when git fails."
  (reviewnator-notes-parse-hunks
   (reviewnator-git-string directory "--literal-pathspecs" "diff" "--no-ext-diff" "--no-color"
                         "-M" "-U3" base tip "--"
                         (delete-dups (delq nil (list (plist-get note :file)
                                                      (plist-get note :old-file)))))))

(defun reviewnator-notes-carry-note (directory note tip base1 base2 &optional renames-fn)
  "Return NOTE carried to the reviewed commit TIP, in DIRECTORY.
A note on the new side moves from its :commit to TIP; a note on the old
side from the merge-base BASE1 to BASE2, and not when they are equal or
BASE1 is unknown.  :file follows a rename, :lines are mapped (see
`reviewnator-notes-map-place'), and :commit becomes TIP.

The note becomes an Outdated note instead when that diff changes its
lines or deletes its file, or when the pull request, from BASE2 to
TIP, no longer changes its file (see `reviewnator-notes-outdated-p'): it
keeps :file, :lines and :commit and gets :outdated t.  RENAMES-FN, when
given, is called with FROM and TO and returns their renames.  When git
fails, NOTE is returned as it is."
  (let* ((old-side (eq (plist-get note :side) 'old))
         (from (if old-side base1 (plist-get note :commit)))
         (to (if old-side base2 tip))
         (file (plist-get note :file))
         (lines (plist-get note :lines)))
    (condition-case nil
        (let* ((place (unless (or (null from) (equal from to))
                        (reviewnator-notes-map-place directory from to file lines
                                                   (and renames-fn
                                                        (funcall renames-fn from to)))))
               (new-file (if place (plist-get place :file) file))
               (changed (or (null base2)
                            (reviewnator-notes-file-changed-p directory base2 tip new-file)))
               (result (copy-sequence note)))
          (if (reviewnator-notes-outdated-p lines (or (plist-get place :diff) "") changed)
              (plist-put result :outdated t)
            (when place
              (setq result (plist-put result :file new-file))
              (setq result (plist-put result :lines (plist-get place :lines))))
            (plist-put result :commit tip)))
      (reviewnator-git-error note))))

(defun reviewnator-notes-placed-again (note location code commit)
  "Return the Outdated NOTE placed again at LOCATION, as a new note would be.
LOCATION is a place of `reviewnator-notes-location'.  Its keys replace
those of NOTE, :code becomes CODE and :commit COMMIT, the reviewed
commit, and :outdated goes.  This function is pure."
  (let ((result (reviewnator-git-plist-remove note :outdated)))
    (cl-loop for (key value) on location by #'cddr
             do (setq result (plist-put result key value)))
    (plist-put (plist-put result :code code) :commit commit)))

(defun reviewnator-notes-carry-reopened (git-dir note)
  "Return the reopened NOTE carried to the reviewed commit of GIT-DIR's review.
The reviewed commit and the merge-base are the refs `tip' and `base' of
the review; an old-side note moves from the merge-base of its :commit
and `base'.  See `reviewnator-notes-carry-note': the note may become
outdated.  NOTE is returned as it is when it is not carried (see
`reviewnator-notes-carried-p') or when the refs cannot be read."
  (let* ((state-file (reviewnator-git-state-file-in git-dir))
         (state (and (file-exists-p state-file) (reviewnator-git-read-state state-file)))
         (clone (plist-get state :clone))
         (id (plist-get state :id))
         (ref (lambda (name)
                (and clone id (file-directory-p clone)
                     (reviewnator-git-string-or-nil clone "rev-parse" "--verify" "--quiet"
                                                  (concat (reviewnator-git-ref id name)
                                                          "^{commit}")))))
         (tip (funcall ref "tip")))
    (if (not (and tip (reviewnator-notes-carried-p note tip)))
        note
      (let ((base (funcall ref "base")))
        (reviewnator-notes-carry-note
         clone note tip
         (and base (eq (plist-get note :side) 'old)
              (reviewnator-git-string-or-nil clone "merge-base" (plist-get note :commit) base))
         base)))))

(defun reviewnator-notes-places (git-dir tip)
  "Return the places of the notes of GIT-DIR that a carry to TIP changes.
Each is a plist (:id ID :file FILE :lines LINES :commit COMMIT :outdated
OUTDATED), the fields of `reviewnator-notes-place-keys' before the carry."
  (mapcan (lambda (note)
            (when (reviewnator-notes-carried-p note tip)
              (list (cons :id (cons (plist-get note :id)
                                    (mapcan (lambda (key) (list key (plist-get note key)))
                                            reviewnator-notes-place-keys))))))
          (plist-get (reviewnator-notes-read git-dir) :notes)))

(defun reviewnator-notes-carry (git-dir directory tip base1 base2)
  "Carry the notes of GIT-DIR to the reviewed commit TIP, running git in DIRECTORY.
BASE1 and BASE2 are the old and the new merge-base.  Each note of
`reviewnator-notes-carried-p' is replaced by `reviewnator-notes-carry-note';
the others stay.  The notes file is written only when a note moved.
Return the number of notes that became outdated."
  (let* ((cache nil)
         (outdated 0)
         (renames-fn (lambda (from to)
                       (let ((key (cons from to)))
                         (or (cdr (assoc key cache))
                             (let ((renames (reviewnator-notes--renames directory from to)))
                               (push (cons key renames) cache)
                               renames)))))
         (notes (reviewnator-notes-read git-dir)))
    (when (seq-some (lambda (note) (reviewnator-notes-carried-p note tip))
                    (plist-get notes :notes))
      (reviewnator-notes-write
       git-dir
       (reviewnator-notes--put
        notes :notes
        (mapcar (lambda (note)
                  (if (reviewnator-notes-carried-p note tip)
                      (let ((carried (reviewnator-notes-carry-note
                                      directory note tip base1 base2 renames-fn)))
                        (when (plist-get carried :outdated)
                          (cl-incf outdated))
                        carried)
                    note))
                (plist-get notes :notes)))))
    outdated))

(defun reviewnator-notes-outdated-report (count)
  "Return the part of a refresh report for COUNT new Outdated notes.
It is `; 2 notes outdated', or the empty string when COUNT is 0 or nil."
  (if (and count (> count 0))
      (format "; %d note%s outdated" count (if (= count 1) "" "s"))
    ""))

(defun reviewnator-notes-carry-report (git-dir directory tip base1 base2)
  "Carry the notes of GIT-DIR to TIP and return the part of the refresh report.
DIRECTORY, TIP, BASE1 and BASE2 are as in `reviewnator-notes-carry'.
The part is that of `reviewnator-notes-outdated-report'."
  (reviewnator-notes-outdated-report
   (reviewnator-notes-carry git-dir directory tip base1 base2)))

(defun reviewnator-notes-restore-places (git-dir places)
  "Put the notes of GIT-DIR back to PLACES, as `reviewnator-notes-places' returns.
A note that is gone stays gone, and a note without a place in PLACES
stays as it is.  A nil field is removed from the note."
  (when places
    (reviewnator-notes-update
     git-dir
     (lambda (notes)
       (reviewnator-notes--put
        notes :notes
        (mapcar (lambda (note)
                  (if-let* ((place (seq-find (lambda (place)
                                               (eql (plist-get place :id)
                                                    (plist-get note :id)))
                                             places)))
                      (let ((result note))
                        (dolist (key reviewnator-notes-place-keys)
                          (setq result (if (plist-get place key)
                                           (plist-put (copy-sequence result) key
                                                      (plist-get place key))
                                         (reviewnator-git-plist-remove result key))))
                        result)
                    note))
                (plist-get notes :notes)))))))

;; A refresh, a restart and undo in `reviewnator-git' carry the notes
;; through these.
(setq reviewnator-git-note-places-function #'reviewnator-notes-places
      reviewnator-git-carry-notes-function #'reviewnator-notes-carry-report
      reviewnator-git-restore-note-places-function #'reviewnator-notes-restore-places)

(provide 'reviewnator-notes)
;;; reviewnator-notes.el ends here
