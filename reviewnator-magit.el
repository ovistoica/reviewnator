;;; reviewnator-magit.el --- Magit side of reviewnator -*- lexical-binding: t; -*-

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

;; The review status sections, the `s' wrapper, the `C-j' change for deleted
;; files, the difftastic glue, the line mapping to the implementing worktree,
;; the ECA chat listing, and the list of internals with its check.
;;
;; Every internal of Magit, `magit-difftastic' and ECA is called from this
;; file only, and each one is in `reviewnator-magit-internals'.
;;
;; A worktree whose git directory holds `reviewnator.eld' is a review
;; worktree.  Its Magit status buffer, however it is opened, turns on
;; `reviewnator-status-mode', which gives the buffer the section inserters of
;; `reviewnator-magit-status-sections' and the review keys.

;;; Code:

(require 'cl-lib)
(require 'magit)
(require 'reviewnator-git)
(require 'reviewnator-host)
(require 'reviewnator-notes)

(declare-function reviewnator-menu "reviewnator" ())
(declare-function reviewnator-refresh "reviewnator" ())
(declare-function reviewnator-note-new "reviewnator" ())
(declare-function reviewnator-note-edit "reviewnator" ())
(declare-function reviewnator-note-delete "reviewnator" ())
(declare-function reviewnator-note-visit "reviewnator" ())

;; `magit-difftastic' is optional; see `reviewnator-magit-difftastic-available-p'.
(defvar magit-difftastic-mode)
(declare-function gfm-mode "markdown-mode" ())
(defvar markdown-fontify-code-blocks-natively)
(defvar markdown-hide-markup)
(declare-function magit-difftastic--stock-default-p "magit-difftastic" ())
(declare-function magit-difftastic--insert-file-sections "magit-difftastic" (files context))
(declare-function magit-difftastic--context-unstaged "magit-difftastic" ())
(declare-function magit-difftastic--context-staged "magit-difftastic" ())
(declare-function magit-difftastic--first-chunk "magit-difftastic" (file-section))
(declare-function magit-difftastic--region-active-p "magit-difftastic" (section))
(declare-function magit-difftastic--region-selected-lines "magit-difftastic" (section))
(declare-function magit-difftastic--chunk-displayed-lines "magit-difftastic" (section))

;;;; Internals

(defconst reviewnator-magit-internals
  '((magit magit--git-wash (2 . many))
    (magit magit-diff-visit--offset (2 . many))
    (magit magit--insert-diff (1 . many))
    (magit-difftastic magit-difftastic--stock-default-p (0 . 0))
    (magit-difftastic magit-difftastic--insert-file-sections (2 . 2))
    (magit-difftastic magit-difftastic--context-unstaged (0 . 0))
    (magit-difftastic magit-difftastic--context-staged (0 . 0))
    (magit-difftastic magit-difftastic--first-chunk (1 . 1))
    (magit-difftastic magit-difftastic--region-active-p (1 . 1))
    (magit-difftastic magit-difftastic--region-selected-lines (1 . 1))
    (magit-difftastic magit-difftastic--chunk-displayed-lines (1 . 1))
    (eca eca-chat-compose-sent-functions variable)
    (eca eca--sessions variable)
    (eca eca-chat--id variable)
    (eca eca--session-workspace-folders (1 . 1))
    (eca eca--session-remove-workspace-folder (2 . 2)))
  "Internals of other packages that reviewnator calls, with what they must be.
Each entry is (OWNER SYMBOL EXPECTED).  OWNER is `magit',
`magit-difftastic' or `eca'.  EXPECTED is the `func-arity' that the
function SYMBOL must have, or `variable' when SYMBOL must be bound as a
variable.  Add an entry before calling a new internal.")

(defun reviewnator-magit-internal-ok-p (entry)
  "Return non-nil when the internal of ENTRY exists as expected.
ENTRY is an element of `reviewnator-magit-internals'."
  (pcase-let ((`(,_owner ,symbol ,expected) entry))
    (if (eq expected 'variable)
        (boundp symbol)
      (and (fboundp symbol)
           (equal (func-arity symbol) expected)))))

(defun reviewnator-magit-failed-internals (owner)
  "Return the entries of `reviewnator-magit-internals' of OWNER that fail.
See `reviewnator-magit-internal-ok-p'."
  (seq-remove #'reviewnator-magit-internal-ok-p
              (seq-filter (lambda (entry) (eq (car entry) owner))
                          reviewnator-magit-internals)))

(defun reviewnator-magit-check-internals ()
  "Signal a `user-error' that names each Magit internal that is missing or changed."
  (when-let* ((failed (reviewnator-magit-failed-internals 'magit)))
    (user-error "Magit internals that reviewnator needs are missing or changed: %s"
                (mapconcat (lambda (entry) (symbol-name (nth 1 entry))) failed ", ")))
  (reviewnator-magit-check-difftastic))

;;;; Review worktrees

(defun reviewnator-magit-review-worktree-p (&optional directory)
  "Return non-nil when DIRECTORY is in a review worktree.
DIRECTORY defaults to `default-directory'.  See
`reviewnator-git-review-worktree'."
  (and (reviewnator-git-review-worktree directory) t))

(defun reviewnator-magit--git-dir ()
  "Return the git directory of the review worktree of this buffer, or nil."
  (plist-get (reviewnator-git-review-worktree) :git-dir))

;;;; Header

(defun reviewnator-magit-progress-text (to-review reviewed)
  "Return the progress line for the files TO-REVIEW and REVIEWED.
TO-REVIEW and REVIEWED are the file names that `git diff -M --name-only'
lists without and with `--cached'.  A file is reviewed when it is only
in REVIEWED, and partly reviewed when it is in both.  The text reads
`N of M files reviewed', followed by `, K partly' when K is not 0."
  (let ((partly (length (seq-intersection to-review reviewed))))
    (concat (format "%d of %d files reviewed"
                    (length (seq-difference reviewed to-review))
                    (length (seq-union to-review reviewed)))
            (if (> partly 0) (format ", %d partly" partly) ""))))

(defun reviewnator-magit--header-line (label &rest values)
  "Return the header line of LABEL, padded, followed by VALUES."
  (apply #'concat (propertize (format "%-11s" label) 'font-lock-face 'magit-section-heading)
         values))

(defun reviewnator-magit-header-lines (facts)
  "Return the lines of the header of a review status buffer, top to bottom.
FACTS is a plist with :id, :title, :author, :kind (see
`reviewnator-git-kind'), :source and :destination
\(branch names), :tip and :subject (short hash and subject of the
reviewed commit), :link, :progress (see `reviewnator-magit-progress-text'),
:state (`open', `merged' or `closed'), :host (the code host, `bitbucket'
when nil) and :submodules, a list of \(PATH OLD NEW) with the short
hashes of each changed submodule.

The lines are `Review:', `Author:', `Kind:' (`Agent review' or `Peer
review'), `Branch:', `Tip:', `Link:' and
`Progress:', then `State:' only when the pull request is merged or
closed, in capitals with the host's word (see
`reviewnator-host-state-name'), then one `Submodule:' line per changed
submodule."
  (let ((hash (lambda (text) (propertize text 'font-lock-face 'magit-hash)))
        (branch (lambda (text) (propertize text 'font-lock-face 'magit-branch-remote))))
    (append
     (list (reviewnator-magit--header-line
            "Review:" (funcall hash (format "#%s" (plist-get facts :id))) " "
            (propertize (or (plist-get facts :title) "") 'font-lock-face 'bold))
           (reviewnator-magit--header-line "Author:" (or (plist-get facts :author) ""))
           (reviewnator-magit--header-line "Kind:"
                                         (reviewnator-git-kind-name (reviewnator-git-kind facts)))
           (reviewnator-magit--header-line
            "Branch:" (funcall branch (plist-get facts :source)) " → "
            (funcall branch (plist-get facts :destination)))
           (reviewnator-magit--header-line
            "Tip:" (funcall hash (plist-get facts :tip)) " " (plist-get facts :subject))
           (reviewnator-magit--header-line
            "Link:" (propertize (plist-get facts :link) 'font-lock-face 'link))
           (reviewnator-magit--header-line
            "Progress:" (propertize (plist-get facts :progress) 'font-lock-face 'success)))
     (when (memq (plist-get facts :state) reviewnator-host-closed-states)
       (list (reviewnator-magit--header-line
              "State:" (propertize (upcase (reviewnator-host-state-name
                                            (reviewnator-host-of facts) (plist-get facts :state)))
                                   'font-lock-face 'warning))))
     (mapcar (pcase-lambda (`(,path ,old ,new))
               (reviewnator-magit--header-line
                "Submodule:" path " " (funcall hash old) " → " (funcall hash new)
                (propertize " (not reviewed here)" 'font-lock-face 'shadow)))
             (plist-get facts :submodules)))))

(defun reviewnator-magit--state ()
  "Return the plist of `reviewnator.eld' of the current review worktree, or nil."
  (when-let* ((review (reviewnator-git-review-worktree)))
    (reviewnator-git-read-state (reviewnator-git-state-file-in (plist-get review :git-dir)))))

(defun reviewnator-magit--changed-submodules (base tip)
  "Return the submodules that change from BASE to TIP, as (PATH OLD NEW).
OLD and NEW are short hashes; an added or deleted submodule has zeros."
  (let ((fields (split-string (or (magit-git-output "diff" "--raw" "--no-renames" "-z"
                                                    base tip)
                                  "")
                              "\0"))
        submodules)
    (while (cdr fields)
      (let ((meta (pop fields))
            (path (pop fields)))
        (when (string-match "\\`:\\([0-7]+\\) \\([0-7]+\\) \\([0-9a-f]+\\) \\([0-9a-f]+\\) "
                            meta)
          (when (member "160000" (list (match-string 1 meta) (match-string 2 meta)))
            (push (list path (match-string 3 meta) (match-string 4 meta)) submodules)))))
    (nreverse submodules)))

(defun reviewnator-magit--name-only (&rest args)
  "Return the files that `git diff -M --name-only ARGS' lists."
  (magit-git-items "diff" "-M" "--name-only" "-z" args))

(defvar-keymap reviewnator-magit-header-section-map
  :doc "Keys on the header of a review status buffer."
  "RET" #'reviewnator-magit-browse-link)

(defun reviewnator-magit-browse-link ()
  "Open the pull request of the current review with `browse-url'."
  (interactive)
  (if-let* ((link (plist-get (reviewnator-magit--state) :link)))
      (browse-url link)
    (user-error "Not in a review worktree")))

(defun reviewnator-magit-insert-header ()
  "Insert the header of the review status buffer.
See `reviewnator-magit-header-lines'.  The reviewed commit is the private
ref `tip' of the review; the submodules are those that change from its
`base' to it."
  (when-let* ((state (reviewnator-magit--state)))
    (let* ((id (plist-get state :id))
           (tip (magit-rev-verify (reviewnator-git-ref id "tip")))
           (base (magit-rev-verify (reviewnator-git-ref id "base")))
           (lines (reviewnator-magit-header-lines
                   (append
                    (list :tip (or (and tip (magit-rev-abbrev tip)) "?")
                          :subject (or (and tip (magit-rev-format "%s" tip)) "")
                          :progress (reviewnator-magit-progress-text
                                     (reviewnator-magit--name-only)
                                     (reviewnator-magit--name-only "--cached"))
                          :submodules (and tip base
                                           (reviewnator-magit--changed-submodules base tip)))
                    state))))
      (magit-insert-section section (reviewnator-header)
        (oset section keymap 'reviewnator-magit-header-section-map)
        (magit-insert-heading (car lines))
        (dolist (line (cdr lines))
          (insert line "\n"))
        (insert "\n")))))

;;;; Description and commits

(defcustom reviewnator-description-fill-column nil
  "Fixed wrap width of the description in the review status buffer, or nil.
The width counts the columns of the Markdown text, without the
indent of the section.  When nil, the description wraps at the body
width of the window that shows the status buffer, minus that indent,
or at 80 columns when no window shows it."
  :type '(choice (const nil) natnum)
  :group 'reviewnator)

(defconst reviewnator-magit--description-indent "  "
  "Indent of each line of the description in the review status buffer.")

(defcustom reviewnator-description-quote-lines 2
  "Lines above and below point that a Description note quotes.
A Description note started without a region quotes the line of the
description at point and this many lines above and below it, clipped
at the start and end of the description.  Lines are lines of the
original Markdown, so a long paragraph on one line counts as one."
  :type 'natnum
  :group 'reviewnator)

(defconst reviewnator-magit--source-properties '(reviewnator-offset nil reviewnator-line nil)
  "Text properties that tie the rendered description to its source, as a plist.
`reviewnator-offset' is the 0-based offset of a character in the source
\(see `reviewnator-magit--description-source'), `reviewnator-line' the
1-based line it is on.  Characters that rendering added have neither.")

(defvar-local reviewnator-magit--description-text nil
  "Source of the description shown in this review status buffer, or nil.
See `reviewnator-magit--description-source'.  Its offsets are those of
the `reviewnator-offset' properties of the rendered description.")

(defconst reviewnator-magit--quote-prefix-regexp
  "\\(?: \\{0,3\\}> ?\\)*"
  "Regexp for the block quote markers at the start of a Markdown line.
It has no group.")

(defconst reviewnator-magit--line-prefix-regexp
  (concat "\\(" reviewnator-magit--quote-prefix-regexp "[ \t]*\\)"
          "\\(\\(?:[-*+]\\|[0-9]+[.)]\\)[ \t]+\\)?")
  "Regexp for the prefix of a Markdown line, matched at its start.
Group 1 is the indent and the block quote markers, which a
continuation line repeats.  Group 2 is the list item marker, whose
characters other than tabs a continuation line replaces with spaces.")

(defconst reviewnator-magit--table-row-regexp
  (concat "\\`" reviewnator-magit--quote-prefix-regexp "[ \t]*|")
  "Regexp for a table row: a line that starts with `|', maybe quoted.")

(defconst reviewnator-magit--fence-regexp
  (concat "\\`" reviewnator-magit--quote-prefix-regexp
          " \\{0,3\\}\\(`\\{3,\\}\\|~\\{3,\\}\\)")
  "Regexp for a line that opens a fenced code block.
Group 1 is the fence.  As in CommonMark, it has at most 3 spaces of
indent after the block quote markers.")

(defun reviewnator-magit--closing-fence-p (line fence)
  "Return non-nil when LINE closes the code block opened by FENCE.
As in CommonMark, the closing fence has the character of FENCE, at
least as many of it, at most 3 spaces of indent after the block quote
markers, and nothing after it but spaces."
  (string-match-p (concat "\\`" reviewnator-magit--quote-prefix-regexp " \\{0,3\\}"
                          (regexp-quote fence) (regexp-quote (substring fence 0 1)) "*"
                          "[ \t]*\\'")
                  line))

(defun reviewnator-magit--without-source (string)
  "Remove `reviewnator-magit--source-properties' from STRING, in place.
Return STRING."
  (remove-text-properties 0 (length string) reviewnator-magit--source-properties string)
  string)

(defun reviewnator-magit--split-line (width)
  "Split the line at point so that its parts fit in WIDTH columns.
Point is at the start of the line.  The line is split at the last
space before WIDTH; a word longer than WIDTH is split at the first
space after it, or left whole.  Each continuation line starts with the
prefix that `reviewnator-magit--line-prefix-regexp' gives, the indent and
quote markers copied with their text properties.  Leaves point
at the start of the last part."
  (looking-at reviewnator-magit--line-prefix-regexp)
  (let* ((marker (or (match-string-no-properties 2) ""))
         ;; Tabs stay, so the text of a continuation starts at the same
         ;; column as the text after the list marker.  The indent and quote
         ;; markers keep their properties, so a `>' keeps its face, but not
         ;; their place in the source: wrapping added them.
         (continuation (reviewnator-magit--without-source
                        (concat (match-string 1)
                                (replace-regexp-in-string "[^\t]" " " marker))))
         (start (- (match-end 0) (point)))
         (done nil))
    (while (not done)
      (let* ((bol (point))
             ;; Trailing spaces do not count: they show nothing.
             (eol (save-excursion (end-of-line) (skip-chars-backward " " bol) (point)))
             (text-start (+ bol start))
             (split (and (> (save-excursion (goto-char eol) (current-column)) width)
                         (reviewnator-magit--split-point
                          text-start (reviewnator-magit--column-position width) eol))))
        (if (not split)
            (setq done t)
          (goto-char split)
          (delete-region (progn (skip-chars-backward " ") (point))
                         (progn (skip-chars-forward " ") (point)))
          (insert "\n" continuation)
          (forward-line 0)
          (setq start (length continuation)))))))

(defun reviewnator-magit--column-position (column)
  "Return the last position of the line at point that is at most at COLUMN.
Columns are display columns: a wide character or a tab counts as wide
as it shows."
  (save-excursion
    (move-to-column column)
    (when (> (current-column) column)
      (backward-char))
    (point)))

(defun reviewnator-magit--split-point (text-start limit eol)
  "Return the position of a space to split the current line at, or nil.
The text of the line starts at TEXT-START and ends at EOL, before any
trailing spaces; LIMIT is the last position at or before the wrap
width.  The space is the last one at or before
LIMIT, else the first one after it.  Either way it lies between text:
a split never leaves an empty part."
  (save-excursion
    (let ((between-text-p
           (lambda ()
             (and (save-excursion (skip-chars-backward " " text-start)
                                  (> (point) text-start))
                  (save-excursion (skip-chars-forward " " eol)
                                  (< (point) eol))))))
      (or (and (< text-start limit)
               (progn (goto-char (min (1+ limit) eol))
                      (cl-loop while (search-backward " " text-start t)
                               when (funcall between-text-p)
                               return (point))))
          (progn (goto-char (max text-start limit))
                 (cl-loop while (search-forward " " eol t)
                          when (progn (backward-char) (funcall between-text-p))
                          return (point)
                          do (forward-char)))))))

(defun reviewnator-magit--wrap-region (width)
  "Wrap the Markdown lines of the current buffer at WIDTH columns.
Each line longer than WIDTH display columns is split at the last space
before WIDTH; a word longer than WIDTH is split at the first space
after it, or left whole.  Lines are only split, never joined.  A
continuation line keeps the indent of its list item and the `> ' of a
block quote.  Lines of a fenced code block and table rows (lines that
start with `|', also in a block quote) are left alone.

Only newlines, spaces and the indent and quote markers of a
continuation are inserted.  The markers are copies of those of the
first line, with their text properties but for
`reviewnator-magit--source-properties'; the rest has none.  So the
buffer may be fontified before."
  (save-excursion
    (let (fence)
      (goto-char (point-min))
      (while (not (eobp))
        (let ((line (buffer-substring-no-properties (point) (line-end-position))))
          (cond
           (fence
            (when (reviewnator-magit--closing-fence-p line fence)
              (setq fence nil)))
           ((string-match reviewnator-magit--fence-regexp line)
            (setq fence (match-string 1 line)))
           ((string-match-p reviewnator-magit--table-row-regexp line))
           (t (reviewnator-magit--split-line width))))
        (forward-line 1)))))

(defun reviewnator-magit--wrap-markdown (text width)
  "Return the Markdown TEXT with its lines wrapped at WIDTH columns.
See `reviewnator-magit--wrap-region'."
  (with-temp-buffer
    (insert text)
    (reviewnator-magit--wrap-region width)
    (buffer-string)))

(defun reviewnator-magit--description-width ()
  "Return the wrap width of the description in the current status buffer.
It is `reviewnator-description-fill-column' when set, else the body width
of the window that shows the buffer, minus the indent of the
description, else 80."
  (or reviewnator-description-fill-column
      (when-let* ((window (get-buffer-window (current-buffer) t)))
        (max 1 (- (window-body-width window)
                  (length reviewnator-magit--description-indent))))
      80))

(defun reviewnator-magit--indent (text indent)
  "Return TEXT with each line that is not empty prefixed with INDENT.
Blank lines at the end go.  The text keeps its properties, its
newlines included; INDENT is inserted without any."
  (with-temp-buffer
    (insert (string-trim-right text))
    (goto-char (point-min))
    (while (not (eobp))
      (unless (eolp)
        (insert indent))
      (forward-line 1))
    (buffer-string)))

(defun reviewnator-magit--markdown-available-p ()
  "Return non-nil when `markdown-mode' is loaded, loading it if it is installed."
  (require 'markdown-mode nil t)
  (featurep 'markdown-mode))

(defun reviewnator-magit--face-height-p (face)
  "Return non-nil when the named FACE has a height, itself or by inheritance."
  (and (symbolp face) (facep face)
       (not (memq (face-attribute face :height nil t) '(nil unspecified)))))

(defun reviewnator-magit--face-attributes (face)
  "Return the attributes of the named FACE as a plist, inheritance resolved.
The plist has neither `:height' nor `:inherit'."
  (cl-loop for (attribute . _) in face-attribute-name-alist
           for value = (face-attribute face attribute nil t)
           unless (or (memq attribute '(:height :inherit))
                      (eq value 'unspecified))
           append (list attribute value)))

(defun reviewnator-magit--plist-face-without-height (face)
  "Return the anonymous FACE, a plist, with no height by any path.
It loses its `:height'.  When a face it inherits from has a height,
the attributes of the inherited faces are merged in under its own,
and its `:inherit' goes."
  (let* ((own (cl-loop for (attribute value) on face by #'cddr
                       unless (eq attribute :height)
                       append (list attribute value)))
         (parents (ensure-list (plist-get own :inherit))))
    (if (not (cl-some #'reviewnator-magit--face-height-p parents))
        own
      (let ((merged (cl-loop for (attribute value) on own by #'cddr
                             unless (eq attribute :inherit)
                             append (list attribute value))))
        (dolist (parent parents merged)
          (when (facep parent)
            (cl-loop for (attribute value)
                     on (reviewnator-magit--face-attributes parent) by #'cddr
                     unless (plist-member merged attribute)
                     do (setq merged (append merged (list attribute value))))))))))

(defun reviewnator-magit--face-without-height-1 (face)
  "Return FACE with no height; see `reviewnator-magit--face-without-height'."
  (cond
   ((reviewnator-magit--face-height-p face)
    (reviewnator-magit--face-attributes face))
   ((keywordp (car-safe face))
    (reviewnator-magit--plist-face-without-height face))
   ;; An old-style face, `(foreground-color . COLOR)', has no height.
   ((memq (car-safe face) '(foreground-color background-color))
    face)
   ((proper-list-p face)
    (mapcar #'reviewnator-magit--face-without-height-1 face))
   (t face)))

(defun reviewnator-magit--face-without-height (face)
  "Return FACE, a `face' property value, with no height by any path.
A named face that has a height, itself or by inheritance, becomes the
plist of its other attributes.  An anonymous face loses its `:height',
and its `:inherit' when an inherited face has a height.  An old-style
face stays.  A face that cannot be read becomes nil, so that one odd
face does not break the status buffer."
  (condition-case nil
      (reviewnator-magit--face-without-height-1 face)
    (error nil)))

(defun reviewnator-magit--fontify-markdown (text)
  "Return TEXT highlighted as GitHub Markdown, with only `font-lock-face'.
TEXT is fontified in a temporary buffer in `gfm-mode', without the
mode hooks, with fenced code blocks highlighted in their language and
the markup shown.  Each `face' of that buffer becomes a
`font-lock-face', without its height; no other property is kept."
  (let ((fontified (with-temp-buffer
                     (insert text)
                     (delay-mode-hooks (gfm-mode))
                     ;; Native fontification starts the major mode of each
                     ;; code block's language, with its hooks (for example
                     ;; `clojure-mode-hook'), in a hidden buffer, on each
                     ;; redraw.  ECA's chat does the same; accepted.
                     (setq-local markdown-fontify-code-blocks-natively t)
                     (setq-local markdown-hide-markup nil)
                     (font-lock-ensure)
                     (buffer-string)))
        (result (substring-no-properties text))
        (pos 0))
    (while (< pos (length fontified))
      (let ((next (next-single-property-change pos 'face fontified (length fontified)))
            (face (get-text-property pos 'face fontified)))
        (when face
          (put-text-property pos next 'font-lock-face
                             (reviewnator-magit--face-without-height face) result))
        (setq pos next)))
    result))

(defun reviewnator-magit--description-source (text)
  "Return the source of the description TEXT: its Markdown, without properties.
Line ends `\\r\\n' become `\\n', here only.  A Description note quotes
this text."
  (string-replace "\r\n" "\n" (substring-no-properties text)))

(defun reviewnator-magit--add-source-properties (text)
  "Return a copy of TEXT with each character tied to its place in TEXT.
Each character gets the `reviewnator-offset' and `reviewnator-line' of
`reviewnator-magit--source-properties'."
  (let ((copy (copy-sequence text))
        (line 1))
    (dotimes (offset (length copy))
      (add-text-properties offset (1+ offset)
                           (list 'reviewnator-offset offset 'reviewnator-line line)
                           copy)
      (when (eq (aref copy offset) ?\n)
        (cl-incf line)))
    copy))

(defun reviewnator-magit--render-description (text width &optional source-properties)
  "Return the description TEXT as it shows in the review status buffer.
TEXT becomes its source first (see
`reviewnator-magit--description-source').  With `markdown-mode', it is
highlighted as Markdown, in `font-lock-face' properties; without it,
it stays plain.  With SOURCE-PROPERTIES, each character of the source
carries its offset and line in it (see
`reviewnator-magit--source-properties').  Then its lines are wrapped at
WIDTH columns \(see `reviewnator-magit--wrap-markdown') and indented;
what that adds carries no offset or line."
  (let* ((text (reviewnator-magit--description-source text))
         (highlighted (if (reviewnator-magit--markdown-available-p)
                          (reviewnator-magit--fontify-markdown text)
                        text)))
    (reviewnator-magit--indent
     (reviewnator-magit--wrap-markdown
      (if source-properties
          (reviewnator-magit--add-source-properties highlighted)
        highlighted)
      width)
     reviewnator-magit--description-indent)))

(defun reviewnator-magit-insert-description ()
  "Insert the description of the pull request, indented.
It is highlighted as Markdown and wrapped at
`reviewnator-magit--description-width', by
`reviewnator-magit--render-description', with the properties that tie it
to its source, which `reviewnator-magit--description-text' keeps.  It
starts collapsed.  Nothing is inserted when the description is empty."
  (setq reviewnator-magit--description-text nil)
  (when-let* ((text (plist-get (reviewnator-magit--state) :description))
              ((not (string-blank-p text))))
    (let ((width (reviewnator-magit--description-width)))
      (setq reviewnator-magit--description-text (reviewnator-magit--description-source text))
      (magit-insert-section (reviewnator-description nil t)
        (magit-insert-heading "Description")
        (insert (reviewnator-magit--render-description text width t) "\n\n")))))

;;;; Description notes

(defun reviewnator-magit--description-region-quote (start end source)
  "Return the text of SOURCE that START to END in this buffer show, or nil.
START to END is a region of a description rendered with its source
properties (see `reviewnator-magit--render-description').  The quote
runs from the first to the last source character in the region, so
the breaks, indents and continuation prefixes that rendering added are
not in it, and the spaces that a wrap took out are.  Return nil when
the region shows no source character."
  (let (first last)
    (dotimes (index (- end start))
      (when-let* ((offset (get-text-property (+ start index) 'reviewnator-offset)))
        (setq first (if first (min first offset) offset)
              last (if last (max last offset) offset))))
    (and first (substring source first (1+ last)))))

(defun reviewnator-magit--description-line (position &optional limit)
  "Return the source line of the rendered description at POSITION.
The line is that of the first source character from POSITION to the
end of its line, newline included, else of the last source character
before POSITION, back to LIMIT (the start of the buffer by default).
Return nil when there is none."
  (let* ((eol (save-excursion (goto-char position) (line-end-position)))
         (found (text-property-not-all position (min (1+ eol) (point-max))
                                       'reviewnator-line nil)))
    (unless found
      (let ((pos position)
            (limit (or limit (point-min))))
        (while (and (> pos limit) (not found))
          (setq pos (1- pos))
          (when (get-text-property pos 'reviewnator-line)
            (setq found pos)))))
    (and found (get-text-property found 'reviewnator-line))))

(defun reviewnator-magit--description-lines-around (source line count)
  "Return LINE of SOURCE with COUNT lines above and below it.
Lines are 1-based lines of SOURCE; the lines are clipped at its start
and end.  Blank lines at the start and end of the result go, so it is
empty when every line is blank."
  (let* ((lines (split-string source "\n"))
         (first (max 1 (- line count)))
         (last (min (length lines) (+ line count))))
    (string-trim (string-join (seq-subseq lines (1- first) last) "\n")
                 "\\(?:[ \t]*\n\\)+" "\\(?:\n[ \t]*\\)+")))

(defun reviewnator-magit--commits (range)
  "Return the commits of RANGE, oldest first, as (HASH SHORT SUBJECT BODY)."
  (mapcar (lambda (record) (split-string record "\0"))
          (split-string (or (magit-git-output "log" "--reverse" "--no-show-signature"
                                              "--format=%H%x00%h%x00%s%x00%b%x1e" range)
                            "")
                        "\x1e\n?" t)))

(defun reviewnator-magit-insert-commits ()
  "Insert the commits of the pull request, from its `base' to its `tip'.
One `commit' section per commit, oldest first.  The heading is the short
hash and the subject; the body, open at start, is the rest of the
message.  `RET' on a commit shows it."
  (when-let* ((id (plist-get (reviewnator-magit--state) :id))
              (commits (reviewnator-magit--commits
                        (format "%s..%s" (reviewnator-git-ref id "base")
                                (reviewnator-git-ref id "tip")))))
    (magit-insert-section (reviewnator-commits)
      (magit-insert-heading (format "Commits of the pull request (%d)" (length commits)))
      (pcase-dolist (`(,hash ,short ,subject ,body) commits)
        (magit-insert-section (commit hash)
          (magit-insert-heading (propertize short 'font-lock-face 'magit-hash) " " subject)
          (unless (string-blank-p (or body ""))
            (insert (propertize (reviewnator-magit--indent
                                 (string-replace "\r\n" "\n" body) "    ")
                                'font-lock-face 'magit-diff-context)
                    "\n"))))
      (insert "\n"))))

;;;; Diff sections

(defun reviewnator-magit--insert-diff (&rest args)
  "Insert `git diff -M ARGS', washed with Magit's diff washer.
Unlike `magit--insert-diff' this leaves out `--ita-visible-in-index', so
a new file shows once and a renamed file shows as a rename."
  (let ((magit-git-global-arguments
         (remove "--literal-pathspecs" magit-git-global-arguments)))
    (magit--git-wash #'magit-diff-wash-diffs t "diff" "-M" args)))

(defun reviewnator-magit-add-untracked ()
  "Mark every untracked file of the review worktree as intent-to-add.
Unstaging a new file removes it from the index; this keeps it a new file
with hunks.  A review worktree has no other untracked files.  As an entry
of `reviewnator-magit-status-sections' it runs before each redraw and
inserts nothing."
  (when-let* ((files (magit-git-items "ls-files" "-z" "--others" "--exclude-standard")))
    (magit-call-git "add" "--intent-to-add" "--" files)))

(defun reviewnator-magit-insert-to-review ()
  "Insert the \"To review\" section: the hunks that are not reviewed yet.
Files switched to difftastic render with it; see
`reviewnator-magit--difftastic-p'."
  (magit-insert-section (unstaged)
    (magit-insert-heading t "To review")
    (if (reviewnator-magit--difftastic-p)
        (reviewnator-magit--insert-difftastic nil)
      (reviewnator-magit--insert-diff
       magit-buffer-diff-args "--no-prefix" "--" magit-buffer-diff-files))))

(defun reviewnator-magit-insert-reviewed ()
  "Insert the \"Reviewed\" section: the reviewed hunks.  It starts open.
Files switched to difftastic render with it; see
`reviewnator-magit--difftastic-p'."
  (magit-insert-section (staged nil nil)
    (magit-insert-heading t "Reviewed")
    (if (reviewnator-magit--difftastic-p)
        (reviewnator-magit--insert-difftastic t)
      (reviewnator-magit--insert-diff
       "--cached" magit-buffer-diff-args "--no-prefix" "--" magit-buffer-diff-files))))

(defvar reviewnator-magit-status-sections
  '(reviewnator-magit-add-untracked
    reviewnator-magit-insert-header
    magit-insert-error-header
    reviewnator-magit-insert-description
    reviewnator-magit-insert-commits
    reviewnator-magit-insert-notes
    reviewnator-magit-insert-sent-notes
    reviewnator-magit-insert-to-review
    reviewnator-magit-insert-reviewed)
  "Section inserters of the status buffer of a review worktree, in order.
`reviewnator-status-mode' makes a copy of it the buffer-local value of
`magit-status-sections-hook'.  To add a section, put its inserter here
at its place.")

;;;; Difftastic

(defun reviewnator-magit--log-line (text)
  "Write TEXT as one line, after the time, to `reviewnator-git-log-buffer'."
  (with-current-buffer (get-buffer-create reviewnator-git-log-buffer)
    (let ((inhibit-read-only t))
      (save-excursion
        (goto-char (point-max))
        (insert (format-time-string "%F %T") " " text "\n")))))

(defun reviewnator-magit-difftastic-available-p ()
  "Return non-nil when review sections may render files with difftastic.
That is when `magit-difftastic' is loaded and each of its internals in
`reviewnator-magit-internals' is as expected."
  (and (featurep 'magit-difftastic)
       (null (reviewnator-magit-failed-internals 'magit-difftastic))))

(defun reviewnator-magit-check-difftastic ()
  "Log one line when review sections can only render stock diffs.
That is when `magit-difftastic' is not loaded, or an internal of it that
reviewnator calls is missing or changed."
  (cond
   ((not (featurep 'magit-difftastic))
    (reviewnator-magit--log-line
     "magit-difftastic is not loaded: the review shows stock diffs"))
   ((reviewnator-magit-failed-internals 'magit-difftastic)
    (reviewnator-magit--log-line
     (format "magit-difftastic internals are missing or changed (%s): the review shows stock diffs"
             (mapconcat (lambda (entry) (symbol-name (nth 1 entry)))
                        (reviewnator-magit-failed-internals 'magit-difftastic)
                        ", "))))))

(defun reviewnator-magit--difftastic-p ()
  "Return non-nil when this status buffer renders files with difftastic.
That is when difftastic is available (see
`reviewnator-magit-difftastic-available-p'), `magit-difftastic-mode' is on,
and the buffer is not all stock: its default rendering is not stock, or
`magit-difftastic-toggle-file-rendering' switched a file."
  (and (reviewnator-magit-difftastic-available-p)
       (bound-and-true-p magit-difftastic-mode)
       (not (magit-difftastic--stock-default-p))))

(defun reviewnator-magit--insert-stock-file (_keep-error &rest args)
  "Insert a stock-rendered file with the review's own diff.
This stands in for `magit--insert-diff', which `magit-difftastic' calls
with ARGS = (\"diff\" ARGS...) for the files that stay stock, so that
those files show as in the stock review sections."
  (pcase-let ((`(,_command . ,rest) (flatten-tree args)))
    (reviewnator-magit--insert-diff rest)))

(defun reviewnator-magit--insert-difftastic (staged)
  "Insert the files of \"To review\", or with STAGED of \"Reviewed\".
Files switched to difftastic render as difftastic chunks, the others
with the review's own diff.  Cancel the section when it has no file."
  (if-let* ((files (if staged
                       (reviewnator-magit--name-only "--cached")
                     (reviewnator-magit--name-only))))
      (progn
        (cl-letf (((symbol-function 'magit--insert-diff)
                   #'reviewnator-magit--insert-stock-file))
          (magit-difftastic--insert-file-sections
           files (if staged
                     (magit-difftastic--context-staged)
                   (magit-difftastic--context-unstaged))))
        (insert "\n"))
    (magit-cancel-section)))

(defun reviewnator-magit--difftastic-chunk-p (section)
  "Return non-nil when SECTION is a difftastic chunk."
  (and section (eq (oref section type) 'magit-difftastic-hunk)))

(defun reviewnator-magit--difftastic-file-p (section)
  "Return non-nil when SECTION is the heading of a file shown with difftastic.
Such a file section has difftastic chunks, or, while its body is not
rendered yet, no stock diff header."
  (and (magit-file-section-p section)
       (reviewnator-magit-difftastic-available-p)
       (or (magit-difftastic--first-chunk section)
           (not (oref section header)))))

(defun reviewnator-magit--name-status (&optional cached)
  "Return the files of `git diff -M --name-status', with `--cached' when CACHED.
Each element is (FILE STATUS . OLD-FILE): FILE is the new path, STATUS
is `new', `deleted', `renamed' or `modified', OLD-FILE is the old path of
a renamed file."
  (let ((items (magit-git-items "diff" (and cached "--cached") "-M" "--name-status" "-z"))
        files)
    ;; Each entry is a status, then one path, or two for a rename or copy.
    (while items
      (let ((status (pop items)))
        (if (string-match-p "\\`[RC]" status)
            (let* ((old (pop items))
                   (new (pop items)))
              (push (if (string-prefix-p "R" status)
                        (cons new (cons 'renamed old))
                      (cons new (cons 'new nil)))
                    files))
          (push (cons (pop items)
                      (cons (pcase (aref status 0) (?A 'new) (?D 'deleted) (_ 'modified))
                            nil))
                files))))
    (nreverse files)))

(defun reviewnator-magit--difftastic-file-section (section)
  "Return the file section of SECTION, a difftastic chunk or file heading.
Return nil for other sections."
  (cond ((reviewnator-magit--difftastic-chunk-p section) (oref section parent))
        ((reviewnator-magit--difftastic-file-p section) section)))

(defun reviewnator-magit--difftastic-rename (section)
  "Return (OLD . NEW) when SECTION shows a renamed file to review with difftastic.
SECTION is a difftastic chunk or file heading in \"To review\"; return
nil otherwise."
  (when-let* ((file-section (reviewnator-magit--difftastic-file-section section))
              ((eq (magit-diff-type file-section) 'unstaged))
              (entry (assoc (oref file-section value) (reviewnator-magit--name-status)))
              ((eq (cadr entry) 'renamed)))
    (cons (cddr entry) (car entry))))

(defun reviewnator-magit--difftastic-file-data (file-section)
  "Return the note data common to every origin, for a difftastic FILE-SECTION.
See `reviewnator-notes-location'.  A difftastic file section has no diff
header, so the status comes from git."
  (let* ((file (oref file-section value))
         (staged (eq (magit-diff-type file-section) 'staged))
         (entry (cdr (assoc file (reviewnator-magit--name-status staged))))
         (old-file (or (cdr entry)
                       (and (not staged) (reviewnator-magit--head-path file)))))
    (list :file file
          :old-file old-file
          :status (if old-file 'renamed (or (car entry) 'modified)))))

(defun reviewnator-magit--difftastic-note-source (section)
  "Return (ORIGIN . DATA) for a note on the difftastic SECTION, or nil.
A difftastic chunk gives `difftastic-chunk', a region in one
`difftastic-region', a difftastic file heading `file'.  Return nil when
SECTION is not difftastic."
  (cond
   ((reviewnator-magit--difftastic-chunk-p section)
    (let* ((region (magit-difftastic--region-active-p section))
           (lines (if region
                      (magit-difftastic--region-selected-lines section)
                    (magit-difftastic--chunk-displayed-lines section)))
           (file-section (oref section parent))
           (data (reviewnator-magit--difftastic-file-data file-section))
           (file (plist-get data :file)))
      (cons (if region 'difftastic-region 'difftastic-chunk)
            (append data
                    (list :section (magit-diff-type file-section)
                          :old-lines (car lines)
                          :new-lines (cdr lines)
                          :staged-hunks (reviewnator-magit--hunks
                                         t (or (plist-get data :old-file) file) file)
                          :unstaged-hunks (reviewnator-magit--hunks nil file))))))
   ((reviewnator-magit--difftastic-file-p section)
    (cons 'file (reviewnator-magit--difftastic-file-data section)))))

;;;; The `s' wrapper

(defun reviewnator-magit--renamed-file (section)
  "Return the file section of SECTION when it is a renamed file to review.
SECTION is a file section or a hunk section.  Return nil when it is in
\"Reviewed\", when the file is not renamed, or for other sections."
  (let ((file (cond ((magit-file-section-p section) section)
                    ((magit-hunk-section-p section) (oref section parent)))))
    (when (and file
               (eq (magit-diff-type section) 'unstaged)
               (oref file source)
               (not (equal (oref file source) (oref file value))))
      file)))

(defun reviewnator-magit--stage-rename (old new)
  "Put the rename of OLD to NEW in the index, with the content of OLD.
Mode and blob come from `HEAD', which is the merge-base."
  (let ((entry (or (magit-git-string "ls-tree" "HEAD" "--" old)
                   (user-error "%s is not in HEAD" old))))
    (pcase-let ((`(,mode ,_type ,blob) (split-string entry "[ \t]+")))
      (magit-call-git "update-index" "--add" "--cacheinfo" (format "%s,%s,%s" mode blob new))
      (magit-call-git "update-index" "--force-remove" "--" old))))

(defun reviewnator-magit-stage ()
  "Mark the change at point as reviewed, as `magit-stage' does.
On the heading of a renamed file, stage both of its paths.  On a hunk of
a renamed file, or a region in one, put the rename in the index first,
so that the hunk applies.  On the rename line itself, stage only the
rename.  Difftastic chunks, regions in them and difftastic file headings
of a renamed file are handled the same way."
  (interactive)
  (let* ((section (magit-current-section))
         (file (and (not (magit-region-sections))
                    (reviewnator-magit--renamed-file section)))
         (difftastic-rename (and (not (magit-region-sections))
                                 (reviewnator-magit--difftastic-rename section))))
    (cond
     ((and difftastic-rename (magit-file-section-p section))
      (magit-with-toplevel
        (magit-run-git "add" "-A" "--" (car difftastic-rename) (cdr difftastic-rename))))
     (difftastic-rename
      (magit-with-toplevel
        (reviewnator-magit--stage-rename (car difftastic-rename) (cdr difftastic-rename)))
      (let ((this-command 'magit-stage))
        (call-interactively #'magit-stage)))
     ((and file (eq section file))
      (magit-with-toplevel
        (magit-run-git "add" "-A" "--" (oref file source) (oref file value))))
     ((and file (equal (oref section value) '(rename)))
      (magit-with-toplevel
        (reviewnator-magit--stage-rename (oref file source) (oref file value)))
      (magit-refresh))
     (file
      (magit-with-toplevel
        (reviewnator-magit--stage-rename (oref file source) (oref file value)))
      (let ((this-command 'magit-stage))
        (call-interactively #'magit-stage)))
     (t
      (let ((this-command 'magit-stage))
        (call-interactively #'magit-stage))))))

;;;; `C-j'

(defun reviewnator-magit--deleted-file-p (section)
  "Return non-nil when SECTION is the file section or a hunk of a deleted file."
  (let ((file (cond ((magit-file-section-p section) section)
                    ((magit-hunk-section-p section) (oref section parent)))))
    (and file
         (stringp (oref file header))
         (string-match-p "^deleted file mode" (oref file header)))))

(defun reviewnator-magit-visit-worktree-file (&optional other-window)
  "Visit the file at point, as `magit-diff-visit-worktree-file' does.
On a deleted file, visit its blob in `HEAD', the merge-base, read-only
in `magit-blob-mode', as `magit-diff-visit-file' does on a removed line,
instead of a new empty file.  With OTHER-WINDOW, visit it in another
window."
  (interactive "P")
  (let ((section (magit-current-section)))
    (if (not (reviewnator-magit--deleted-file-p section))
        (magit-diff-visit-worktree-file other-window)
      (let ((line (and (magit-hunk-section-p section)
                       (> (point) (oref section content))
                       (magit-diff-hunk-line section t)))
            (file (oref (if (magit-hunk-section-p section) (oref section parent) section)
                        value)))
        (magit-with-toplevel
          (funcall (if other-window #'magit-find-file-other-window #'magit-find-file)
                   (magit-rev-abbrev "HEAD") file))
        (when line
          (goto-char (point-min))
          (forward-line (1- line)))))))

;;;; Review notes

(defun reviewnator-magit--file-status (file-section)
  "Return the status of the file of FILE-SECTION in its diff.
It is `new', `deleted', `renamed' or `modified'."
  (let ((header (oref file-section header))
        (source (oref file-section source)))
    (cond ((and (stringp header) (string-match-p "^new file mode" header)) 'new)
          ((and (stringp header) (string-match-p "^deleted file mode" header)) 'deleted)
          ((and source (not (equal source (oref file-section value)))) 'renamed)
          (t 'modified))))

(defun reviewnator-magit--head-path (path)
  "Return the path in `HEAD' of PATH in the index, when the index renamed it.
Return nil when the index has no rename to PATH."
  (let ((items (magit-git-items "diff" "--cached" "-M" "--name-status" "-z"))
        found)
    ;; Each entry is a status, then one path, or two for a rename or copy.
    (while (and items (not found))
      (let ((status (pop items)))
        (if (string-match-p "\\`[RC]" status)
            (let ((old (pop items))
                  (new (pop items)))
              (when (and (string-prefix-p "R" status) (equal new path))
                (setq found old)))
          (pop items))))
    found))

(defun reviewnator-magit--hunks (cached &rest paths)
  "Return the ranges of `git diff -U0 -M -- PATHS', with `--cached' when CACHED.
See `reviewnator-notes-parse-hunks'."
  (reviewnator-notes-parse-hunks
   (or (magit-git-output "diff" (and cached "--cached") "-U0" "-M" "--no-ext-diff"
                         "--no-color" "--" (delete-dups (delq nil paths)))
       "")))

(defun reviewnator-magit--file-data (file-section)
  "Return the note data common to every origin, for FILE-SECTION.
See `reviewnator-notes-location'."
  (let* ((file (oref file-section value))
         (source (oref file-section source))
         (old-file (or (and source (not (equal source file)) source)
                       (and (eq (magit-diff-type file-section) 'unstaged)
                            (reviewnator-magit--head-path file)))))
    (list :file file
          :old-file old-file
          :status (if old-file 'renamed (reviewnator-magit--file-status file-section)))))

(defun reviewnator-magit--hunk-data (hunk)
  "Return the note data of the stock HUNK, and of the region in it.
Its keys are those of the `stock-hunk' and `stock-region' methods of
`reviewnator-notes-location'."
  (let* ((data (reviewnator-magit--file-data (oref hunk parent)))
         (file (plist-get data :file))
         (old-file (or (plist-get data :old-file) file))
         (body (split-string (buffer-substring-no-properties (oref hunk content) (oref hunk end))
                             "\n"))
         (body (if (equal (car (last body)) "") (butlast body) body))
         (line-index (lambda (position)
                       (min (1- (length body))
                            (count-lines (oref hunk content)
                                         (save-excursion (goto-char position)
                                                         (line-beginning-position)))))))
    (append data
            (list :section (magit-diff-type hunk)
                  :from-start (car (oref hunk from-range))
                  :to-start (car (oref hunk to-range))
                  :body body
                  :selected (and (magit-section-internal-region-p hunk)
                                 (cons (funcall line-index (region-beginning))
                                       (funcall line-index (region-end))))
                  :staged-hunks (reviewnator-magit--hunks t old-file file)
                  :unstaged-hunks (reviewnator-magit--hunks nil file)))))

(defun reviewnator-magit-note-source ()
  "Return (ORIGIN . DATA) for a note on point or the region in the status buffer.
ORIGIN and DATA are the arguments of `reviewnator-notes-location'.  A
stock hunk gives `stock-hunk', a region in one `stock-region', a file
heading, or the `rename from/to' lines of a hunk section without
ranges, `file'.  Difftastic sections: see
`reviewnator-magit--difftastic-note-source'.  The Description section,
and a region in it, give `description': see
`reviewnator-magit--description-note-source'.  Any other place gives
`general', a note without a place."
  (let ((section (magit-current-section)))
    (or (reviewnator-magit--description-note-source)
        (reviewnator-magit--difftastic-note-source section)
        (reviewnator-magit--stock-note-source section))))

(defun reviewnator-magit--top-section (type)
  "Return the top-level section of TYPE in this status buffer, or nil."
  (and magit-root-section
       (seq-find (lambda (section) (eq (oref section type) type))
                 (oref magit-root-section children))))

(defun reviewnator-magit--description-section ()
  "Return the Description section of this status buffer, or nil."
  (reviewnator-magit--top-section 'reviewnator-description))

(defun reviewnator-magit--description-note-source ()
  "Return (description . DATA) for a note on the description, or nil.
DATA has :quote, the source Markdown that the note quotes.  With an
active region that touches the Description section, the quote is the
selected source text (see `reviewnator-magit--description-region-quote');
a region that reaches outside the section, or that selects no source
text, signals a `user-error'.  Without a region, with point in the
section, it is the source line at point and
`reviewnator-description-quote-lines' lines above and below it; point on
the heading counts as line 1.  When those lines are all blank, signal
a `user-error'.  Return nil when neither applies."
  (when-let* ((section (reviewnator-magit--description-section))
              (source reviewnator-magit--description-text))
    (let ((start (oref section start))
          (end (oref section end)))
      (if (use-region-p)
          (let ((region-start (region-beginning))
                (region-end (region-end)))
            (when (and (< region-start end) (> region-end start))
              (let ((quote (and (<= start region-start) (<= region-end end)
                                (reviewnator-magit--description-region-quote
                                 region-start region-end source))))
                (unless quote
                  (user-error "Select text inside the description"))
                (list 'description :quote quote))))
        (when (and (<= start (point)) (< (point) end))
          (let ((quote (reviewnator-magit--description-lines-around
                        source
                        (or (and (>= (point) (oref section content))
                                 (reviewnator-magit--description-line
                                  (point) (oref section content)))
                            1)
                        reviewnator-description-quote-lines)))
            (when (string-empty-p quote)
              (user-error "No text of the description here; put point on a line or select text"))
            (list 'description :quote quote)))))))

(defun reviewnator-magit--stock-note-source (section)
  "Return (ORIGIN . DATA) for a note on the stock diff SECTION.
A section that is not a file or a hunk to review or reviewed gives
\(general), a note without a place.  See `reviewnator-magit-note-source'."
  (when (and (magit-hunk-section-p section) (not (oref section to-range)))
    (setq section (oref section parent)))
  (cond
   ((not (memq (and section (magit-diff-type section)) '(unstaged staged)))
    (list 'general))
   ((magit-file-section-p section)
    (cons 'file (reviewnator-magit--file-data section)))
   ((magit-hunk-section-p section)
    (let ((data (reviewnator-magit--hunk-data section)))
      (cons (if (plist-get data :selected) 'stock-region 'stock-hunk) data)))
   (t (list 'general))))

(defvar-keymap reviewnator-magit-note-section-map
  :doc "Keys on a review note in the review status buffer."
  "RET" #'reviewnator-note-visit
  "<return>" #'reviewnator-note-visit
  "e" #'reviewnator-note-edit
  "k" #'reviewnator-note-delete)

(defclass reviewnator-magit-note-section (magit-section)
  ((keymap :initform 'reviewnator-magit-note-section-map))
  "Section of one review note in the \"Review notes\" section.
Its value is the id of the note.")

(defun reviewnator-magit-note-at-point ()
  "Return the id of the review note at point in the status buffer, or nil."
  (magit-section-value-if 'reviewnator-magit-note-section))

(defun reviewnator-magit--first-line (text)
  "Return the first line of TEXT."
  (car (split-string text "\n")))

(defun reviewnator-magit-insert-notes ()
  "Insert the \"Review notes (N)\" section: the unsent notes of the review.
Each note is a collapsed child: its place, `(outdated)' for an Outdated
note, and the first line of its instruction; the body holds the full
instruction and the code.  Insert
nothing when the review has no unsent note."
  (when-let* ((notes (reviewnator-notes-unsent
                      (reviewnator-notes-read (reviewnator-magit--git-dir)))))
    (magit-insert-section (reviewnator-notes)
      (magit-insert-heading
        (propertize (format "Review notes (%d)" (length notes))
                    'font-lock-face 'magit-section-heading))
      (dolist (note notes)
        (magit-insert-section (reviewnator-magit-note-section (plist-get note :id) t)
          (magit-insert-heading
            (concat (propertize (reviewnator-notes-place note) 'font-lock-face 'magit-filename)
                    (if (plist-get note :outdated)
                        (propertize " (outdated)" 'font-lock-face 'warning)
                      "")
                    "  "
                    (reviewnator-magit--first-line (plist-get note :instruction))))
          (reviewnator-magit--insert-note-body note)))
      (insert "\n"))))

;;;; Sent notes

(defun reviewnator-magit--clock (time)
  "Return the clock time HH:MM of TIME, an ISO 8601 string, as it was written.
The sent mark holds the local time of the send, so its clock is shown
as is."
  (if (and time (string-match "T\\([0-9][0-9]:[0-9][0-9]\\)" time))
      (match-string 1 time)
    "--:--"))

(defun reviewnator-magit--insert-note-body (note)
  "Insert the full instruction of NOTE, then its code or its quote, indented.
The code of a note on lines follows `    │ ', the quote of a
Description note `    > '."
  (insert (mapconcat (lambda (line) (concat "    " line))
                     (split-string (plist-get note :instruction) "\n")
                     "\n")
          "\n")
  (when-let* ((code (plist-get note :code)))
    (insert (propertize (mapconcat (lambda (line) (concat "    │ " line))
                                   (split-string (string-trim-right code "\n+") "\n")
                                   "\n")
                        'font-lock-face 'shadow)
            "\n"))
  (when-let* ((quote (reviewnator-notes-quote note)))
    (insert (propertize (reviewnator-notes-quote-lines quote "    > ")
                        'font-lock-face 'shadow)
            "\n")))

(defun reviewnator-magit-insert-sent-notes ()
  "Insert the \"Sent notes (M)\" section: the sent notes, by batch.
One child per batch, newest first, headed `Batch N · HH:MM · <target>';
the newest batch starts open, the older ones collapsed.  Inside, the
notes are in batch order, each with its number.  Insert nothing while no
batch was sent."
  (when-let* ((batches (reviewnator-notes-sent-batches
                        (reviewnator-notes-read (reviewnator-magit--git-dir)))))
    (magit-insert-section (reviewnator-sent-notes)
      (magit-insert-heading
        (propertize (format "Sent notes (%d)"
                            (apply #'+ (mapcar (lambda (batch)
                                                 (length (plist-get batch :notes)))
                                               batches)))
                    'font-lock-face 'magit-section-heading))
      (let ((newest t))
        (dolist (batch batches)
          (magit-insert-section (reviewnator-sent-batch (plist-get batch :batch) (not newest))
            (magit-insert-heading
              (format "Batch %s · %s · %s" (plist-get batch :batch)
                      (reviewnator-magit--clock (plist-get batch :time))
                      (or (plist-get batch :target-title) (plist-get batch :target))))
            (dolist (note (plist-get batch :notes))
              (magit-insert-section (reviewnator-magit-note-section (plist-get note :id) t)
                (magit-insert-heading
                  (concat (format "%s. " (or (plist-get (plist-get note :sent) :number) "?"))
                          (propertize (reviewnator-notes-place note)
                                      'font-lock-face 'magit-filename)
                          "  "
                          (reviewnator-magit--first-line (plist-get note :instruction))))
                (reviewnator-magit--insert-note-body note))))
          (setq newest nil)))
      (insert "\n"))))

(defun reviewnator-magit--show-status (worktree)
  "Show the status buffer of the review WORKTREE and make it current.
An existing status buffer is shown as it is, not redrawn."
  (let* ((default-directory (file-name-as-directory worktree))
         (buffer (or (magit-get-mode-buffer 'magit-status-mode)
                     (magit-status-setup-buffer default-directory))))
    (unless (eq buffer (window-buffer))
      (pop-to-buffer buffer))
    (set-buffer buffer)))

(defun reviewnator-magit-visit-header (worktree)
  "Show the status buffer of the review WORKTREE with point on its header.
This is where a General note points."
  (reviewnator-magit--show-status worktree)
  (goto-char (if-let* ((header (reviewnator-magit--top-section 'reviewnator-header)))
                 (oref header start)
               (point-min))))

(defun reviewnator-magit--description-quote-position (section quote)
  "Return where QUOTE starts in the rendered description SECTION, or nil.
QUOTE is found in the source of the description; the position is that
of the first rendered character at or after its start."
  (when-let* ((source reviewnator-magit--description-text)
              (offset (string-search quote source)))
    (let ((pos (oref section content))
          (end (oref section end))
          found)
      (while (and (not found) pos (< pos end))
        (let ((here (get-text-property pos 'reviewnator-offset)))
          (if (and here (>= here offset))
              (setq found pos)
            (setq pos (next-single-property-change pos 'reviewnator-offset nil end)))))
      found)))

(defun reviewnator-magit-visit-description (worktree quote)
  "Show the status buffer of WORKTREE with point on QUOTE in its description.
The Description section opens.  When the description no longer holds
QUOTE, point goes to its heading; without a description, to the header."
  (reviewnator-magit--show-status worktree)
  (if-let* ((section (reviewnator-magit--description-section)))
      (progn
        (magit-section-show section)
        (goto-char (or (reviewnator-magit--description-quote-position section quote)
                       (oref section start))))
    (reviewnator-magit-visit-header worktree)))

(defun reviewnator-magit-refresh-status (worktree)
  "Redraw the Magit status buffer of WORKTREE, when there is one."
  (let ((default-directory (file-name-as-directory worktree)))
    (when-let* ((buffer (magit-get-mode-buffer 'magit-status-mode)))
      (with-current-buffer buffer
        (magit-refresh-buffer)))))

;;;; Notes under the code

(defun reviewnator-magit--hunk-body (hunk)
  "Return the diff lines of the stock HUNK, each without its newline."
  (let ((body (split-string (buffer-substring-no-properties (oref hunk content) (oref hunk end))
                            "\n")))
    (if (equal (car (last body)) "") (butlast body) body)))

(defun reviewnator-magit--draw-hunk-notes (hunk notes cache)
  "Show the NOTES that point at lines of the stock HUNK under those lines.
CACHE is a hash table that keeps the file data of each file section
during one redraw.  See `reviewnator-notes-hunk-lines'."
  (let* ((file-section (oref hunk parent))
         (key (cons (oref file-section value) (magit-diff-type hunk)))
         (common
          (or (gethash key cache)
              (puthash key
                       (let* ((data (reviewnator-magit--file-data file-section))
                              (file (plist-get data :file)))
                         (append data
                                 (list :staged-hunks
                                       (reviewnator-magit--hunks
                                        t (or (plist-get data :old-file) file) file)
                                       :unstaged-hunks (reviewnator-magit--hunks nil file))))
                       cache)))
         (data (append (list :section (magit-diff-type hunk)
                             :from-start (car (oref hunk from-range))
                             :to-start (car (oref hunk to-range))
                             :body (reviewnator-magit--hunk-body hunk))
                       common)))
    (pcase-dolist (`(,id ,first ,last) (reviewnator-notes-hunk-lines notes data))
      (save-excursion
        (goto-char (oref hunk content))
        (forward-line first)
        (let ((start (point)))
          (forward-line (- last first))
          (reviewnator-notes-add-overlays
           start (line-end-position)
           (seq-find (lambda (note) (eql (plist-get note :id) id)) notes)))))))

(defun reviewnator-magit-draw-notes ()
  "Show the notes under the stock hunks of this review status buffer.
They are the notes of `reviewnator-notes-under-code'.
Do it only when `reviewnator-show-notes-under-code' is non-nil; else
remove what was shown.  Only files that a note names are looked at."
  (reviewnator-notes-clear-overlays)
  (when-let* ((_ reviewnator-show-notes-under-code)
              (_ magit-root-section)
              (gitdir (reviewnator-magit--git-dir))
              (notes (seq-filter (lambda (note) (plist-get note :lines))
                                 (reviewnator-notes-under-code (reviewnator-notes-read gitdir)))))
    (let ((files (delq nil (mapcan (lambda (note)
                                     (list (plist-get note :file) (plist-get note :old-file)))
                                   notes)))
          (cache (make-hash-table :test #'equal)))
      (magit-map-sections
       (lambda (section)
         (when (and (eq (oref section type) 'hunk)
                    (oref section to-range)
                    (memq (magit-diff-type section) '(unstaged staged)))
           (let ((file-section (oref section parent)))
             (when (or (member (oref file-section value) files)
                       (member (oref file-section source) files))
               (reviewnator-magit--draw-hunk-notes section notes cache)))))))))

(defun reviewnator-magit--draw-notes-after-refresh ()
  "Show the notes under the hunks after each redraw of a review status buffer.
On `magit-refresh-buffer-hook'."
  (when (bound-and-true-p reviewnator-status-mode)
    (reviewnator-magit-draw-notes)))

(add-hook 'magit-refresh-buffer-hook #'reviewnator-magit--draw-notes-after-refresh)

;;;; The mode

(defvar-keymap reviewnator-status-mode-map
  :doc "Keys of the status buffer of a review worktree.
`s' is bound directly: Magit binds it to `magit-stage-files', which the
section keymaps remap to `magit-stage', and a remap does not chain."
  "s" #'reviewnator-magit-stage
  "<remap> <magit-stage>" #'reviewnator-magit-stage
  "<remap> <magit-diff-visit-worktree-file>" #'reviewnator-magit-visit-worktree-file
  "R" #'reviewnator-refresh
  ;; On a file section `R' is `magit-file-rename'; a review has no use for it.
  "<remap> <magit-file-rename>" #'reviewnator-refresh
  "." #'reviewnator-note-new
  "C-c r" #'reviewnator-menu)

(define-minor-mode reviewnator-status-mode
  "Status buffer of a review worktree.
The buffer shows only the hunks to review and the reviewed hunks.  `s'
marks a hunk as reviewed, also in renamed and new files; `u' sends it
back.

\\{reviewnator-status-mode-map}"
  :lighter " Review"
  (if reviewnator-status-mode
      (setq-local magit-status-sections-hook (copy-sequence reviewnator-magit-status-sections))
    (kill-local-variable 'magit-status-sections-hook)))

;;;###autoload
(defun reviewnator-status-maybe-enable ()
  "Turn on `reviewnator-status-mode' in the status buffer of a review worktree.
This is on `magit-status-mode-hook', which runs before the first redraw
each time a status buffer is set up, by any command."
  (when (reviewnator-magit-review-worktree-p)
    (reviewnator-status-mode 1)))

(add-hook 'magit-status-mode-hook #'reviewnator-status-maybe-enable)

;;;; Showing a review

(defun reviewnator-magit-show (worktree)
  "Show the Magit status buffer of the review worktree WORKTREE."
  (magit-status-setup-buffer (file-name-as-directory worktree)))

;;;; Line in the implementing worktree

(defun reviewnator-magit-file-at-point ()
  "Return (FILE . LINE) for the diff section at point in the status buffer.
FILE is the new path of the file.  LINE is the line at point in the file
of the review worktree, which equals the reviewed commit, or nil on a
file section.  A reviewed hunk counts in the index, so its line is
mapped to the worktree.  On a difftastic chunk LINE is the first
new-side row of the chunk, or nil when the chunk has only removed rows.
Return nil elsewhere."
  (let ((section (magit-current-section)))
    (when (and (magit-hunk-section-p section) (not (oref section to-range)))
      (setq section (oref section parent)))
    (cond
     ((reviewnator-magit--difftastic-chunk-p section)
      (let* ((file-section (oref section parent))
             (file (oref file-section value))
             (new (cdr (magit-difftastic--chunk-displayed-lines section)))
             (line (and new (apply #'min new))))
        (cons file
              (if (and line (eq (magit-diff-type file-section) 'staged))
                  (magit-with-toplevel (magit-diff-visit--offset line file))
                line))))
     ((magit-file-section-p section)
      (cons (oref section value) nil))
     ((magit-hunk-section-p section)
      (let ((file (oref (oref section parent) value))
            (line (magit-diff-hunk-line section nil)))
        (cons file
              (if (eq (magit-diff-type section) 'staged)
                  (magit-with-toplevel (magit-diff-visit--offset line file))
                line)))))))

(defun reviewnator-magit-implementing-line (implementing file line commit)
  "Return LINE of FILE at COMMIT, mapped to FILE in the worktree IMPLEMENTING.
The mapping goes through `git diff COMMIT -- FILE' there, so it follows
commits and uncommitted edits.  A removed line maps to the first line
after the removed block; at the end of the file that is the last line."
  (let* ((default-directory (file-name-as-directory implementing))
         (mapped (magit-diff-visit--offset line file commit))
         (count (with-temp-buffer
                  (insert-file-contents (expand-file-name file))
                  (count-lines (point-min) (point-max)))))
    (max 1 (min mapped count))))

;;;; ECA chats

;; ECA is optional: these names exist only once it is loaded, and
;; `reviewnator-magit-eca-available-p' checks the internals among them.
(defvar eca--sessions)
(defvar eca-chat--id)
(declare-function eca-vals "eca-util" (map))
(declare-function eca-session-for-root "eca-util" (root))
(declare-function eca--session-workspace-folders "eca-util" (session))
(declare-function eca-chat-buffers "eca-chat" (session))
(declare-function eca-chat-status "eca-chat" (buffer))
(declare-function eca-chat-title "eca-chat" ())
(declare-function eca-chat-compose "eca-chat-compose" ())

(defun reviewnator-magit-eca-available-p (&optional delivery)
  "Return non-nil when ECA is loaded and its chats can be listed.
That is when each ECA row of `reviewnator-magit-internals' is as
expected, except `eca-chat-compose-sent-functions'.  With DELIVERY,
that row must hold too, and `eca-chat-compose' must exist: then a batch
can go through ECA's compose buffer and be marked sent when it goes
out."
  (and (featurep 'eca-chat)
       (null (seq-remove (lambda (entry)
                           (and (not delivery)
                                (eq (nth 1 entry) 'eca-chat-compose-sent-functions)))
                         (reviewnator-magit-failed-internals 'eca)))
       (or (not delivery) (fboundp 'eca-chat-compose))))

(defun reviewnator-magit--eca-session-name (session)
  "Return the name of the ECA SESSION: the name of its first folder."
  (if-let* ((folder (car (eca--session-workspace-folders session))))
      (file-name-nondirectory (directory-file-name folder))
    "unknown"))

(defun reviewnator-magit-eca-chats (clone)
  "Return a chat record for each open chat of each ECA session.
A record is (:id :title :text :status :session :time :owner :buffer):
the chat id, its title, the text of its buffer, its `eca-chat-status',
the session name, a number that is larger for a newer chat of the same
session, non-nil :owner for a chat of the session that owns the
directory CLONE (`eca-session-for-root'), and the chat buffer.  ECA
keeps no time for a chat, so :time is the chat's place in its session.
Return nil when ECA is not available (`reviewnator-magit-eca-available-p')."
  (when (reviewnator-magit-eca-available-p)
    (let ((owner (and clone (eca-session-for-root clone)))
          records)
      (dolist (session (eca-vals eca--sessions))
        (let ((name (reviewnator-magit--eca-session-name session))
              (time 0))
          ;; `eca-chat-buffers' lists the live chats, oldest first.
          (dolist (buffer (eca-chat-buffers session))
            (when-let* ((id (buffer-local-value 'eca-chat--id buffer)))
              (push (with-current-buffer buffer
                      (list :id id
                            :title (substring-no-properties (eca-chat-title))
                            :text (save-restriction
                                    (widen)
                                    (buffer-substring-no-properties (point-min) (point-max)))
                            :status (eca-chat-status buffer)
                            :session name
                            :time (cl-incf time)
                            :owner (eq session owner)
                            :buffer buffer))
                    records)))))
      (nreverse records))))

(defun reviewnator-magit-eca-compose (chat text on-sent)
  "Open ECA's compose buffer for the chat buffer CHAT, with TEXT after its draft.
`eca-chat-compose' moves the draft of CHAT into a new compose buffer;
TEXT goes after it.  ON-SENT is called with the chat id and the chat
title once the compose buffer sent its text, through a buffer-local
`eca-chat-compose-sent-functions'.  A cancel calls nothing.  Return the
compose buffer."
  (let* ((before (buffer-list))
         (compose (progn (with-current-buffer chat
                           (eca-chat-compose))
                         (seq-find (lambda (buffer)
                                     (with-current-buffer buffer
                                       (derived-mode-p 'eca-chat-compose-mode)))
                                   (seq-difference (buffer-list) before)))))
    (unless compose
      (error "ECA opened no compose buffer"))
    (with-current-buffer compose
      (save-excursion
        (goto-char (point-max))
        (unless (bobp)
          (insert "\n\n"))
        (insert text))
      (add-hook 'eca-chat-compose-sent-functions
                (lambda (target _text)
                  (funcall on-sent
                           (buffer-local-value 'eca-chat--id target)
                           (with-current-buffer target
                             (substring-no-properties (eca-chat-title)))))
                nil t))
    compose))

;;;; ECA workspace folders

(declare-function eca--session-remove-workspace-folder "eca-util" (session folder))

(defun reviewnator-magit-eca-remove-folder (folder)
  "Remove FOLDER from every ECA session that has it as a workspace folder.
A review worktree should never get in (see
`reviewnator--editor-services-setup'); this cleans up at finish when it
did.  ECA refuses to remove the last folder of a session: such a
session is left as is, with a message.  Do nothing when ECA is not
available (`reviewnator-magit-eca-available-p')."
  (when (reviewnator-magit-eca-available-p)
    ;; Names are compared after `file-truename': FOLDER may be gone already.
    (let ((target (directory-file-name (file-truename folder))))
      (dolist (session (eca-vals eca--sessions))
        (let ((folders (eca--session-workspace-folders session)))
          (dolist (found (seq-filter (lambda (it)
                                       (string= (directory-file-name (file-truename it))
                                                target))
                                     folders))
            (if (cdr folders)
                (eca--session-remove-workspace-folder session found)
              (message "ECA session %s has only %s as folder; it stays until eca-stop"
                       (reviewnator-magit--eca-session-name session) found))))))))

(provide 'reviewnator-magit)
;;; reviewnator-magit.el ends here
