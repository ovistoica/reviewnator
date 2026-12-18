;;; reviewnator-magit-test.el --- Magit smoke tests of reviewnator -*- lexical-binding: t; -*-

;;; Commentary:

;; Smoke tests on a fixture review in the real Magit status buffer, and the
;; test of the list of internals.  Run them after each upgrade of Magit.
;; The git tests are skipped below git 2.43.

;;; Code:

(require 'buttercup)
(require 'reviewnator-magit)
;; The header names a state with the word of the review's host.
(require 'reviewnator-bitbucket)
(require 'magit-difftastic)
(require 'reviewnator-status-fixture
         (expand-file-name "reviewnator-status-fixture"
                           (file-name-directory (or load-file-name buffer-file-name))))

(describe "The progress line"
  (it "counts a file as reviewed when its changes are only staged"
    (expect (reviewnator-magit-progress-text '("a.txt" "b.txt") '("c.txt"))
            :to-equal "1 of 3 files reviewed"))

  (it "adds the files that are partly reviewed"
    (expect (reviewnator-magit-progress-text '("a.txt" "b.txt") '("b.txt" "c.txt" "d.txt"))
            :to-equal "2 of 4 files reviewed, 1 partly"))

  (it "reads 0 of 0 when nothing is changed"
    (expect (reviewnator-magit-progress-text nil nil) :to-equal "0 of 0 files reviewed")))

(describe "The header lines"
  :var (facts)
  (before-each
    (setq facts (list :id 14593 :title "Change report part currencies"
                      :author "Agent Smith" :source "feature/currencies" :destination "main"
                      :tip "a1b2c3d" :subject "Convert report parts to EUR"
                      :link "https://bitbucket.org/ws/kapital/pull-requests/14593"
                      :progress "2 of 5 files reviewed, 1 partly"
                      :state 'open)))

  (it "has one fact per line and no State line for an open pull request"
    (expect (reviewnator-magit-header-lines facts)
            :to-equal
            '("Review:    #14593 Change report part currencies"
              "Author:    Agent Smith"
              "Kind:      Agent review"
              "Branch:    feature/currencies → main"
              "Tip:       a1b2c3d Convert report parts to EUR"
              "Link:      https://bitbucket.org/ws/kapital/pull-requests/14593"
              "Progress:  2 of 5 files reviewed, 1 partly")))

  (it "adds a State line for a merged or a declined pull request"
    (expect (car (last (reviewnator-magit-header-lines (plist-put facts :state 'merged))))
            :to-equal "State:     MERGED")
    (expect (car (last (reviewnator-magit-header-lines (plist-put facts :state 'closed))))
            :to-equal "State:     DECLINED"))

  (it "names the state with the word of the review's host"
    (cl-defmethod reviewnator-host-state-name ((_host (eql magit-test)) _state) "shut")
    (expect (car (last (reviewnator-magit-header-lines
                        (thread-first facts
                                      (plist-put :state 'closed)
                                      (plist-put :host 'magit-test)))))
            :to-equal "State:     SHUT"))

  (it "adds one Submodule line per changed submodule, after the State line"
    (expect (last (reviewnator-magit-header-lines
                   (thread-first facts
                                 (plist-put :state 'merged)
                                 (plist-put :submodules '(("sql/pg_bitemporal" "a1b2c3d" "e4f5a6b")
                                                          ("vendor/lib" "0000000" "1234567")))))
                  3)
            :to-equal
            '("State:     MERGED"
              "Submodule: sql/pg_bitemporal a1b2c3d → e4f5a6b (not reviewed here)"
              "Submodule: vendor/lib 0000000 → 1234567 (not reviewed here)"))))

(describe "Wrapping the description"
  (it "splits a long paragraph at the last space before the width"
    (expect (reviewnator-magit--wrap-markdown
             "The quick brown fox jumps over the lazy dog and runs away." 20)
            :to-equal "The quick brown fox\njumps over the lazy\ndog and runs away."))

  (it "continues a long list item under its text"
    (expect (reviewnator-magit--wrap-markdown
             (concat "- The quick brown fox jumps over the lazy dog.\n"
                     "  1. One two three four five six seven.")
             20)
            :to-equal (concat "- The quick brown\n  fox jumps over the\n  lazy dog.\n"
                              "  1. One two three\n     four five six\n     seven.")))

  (it "continues a block quote with its marker"
    (expect (reviewnator-magit--wrap-markdown "> The quick brown fox jumps over the lazy dog." 20)
            :to-equal "> The quick brown\n> fox jumps over the\n> lazy dog."))

  (it "leaves fenced code blocks and table rows alone"
    (let ((text (concat "```clojure\n(defn the-quick-brown-fox [jumps over the lazy dog])\n```\n"
                        "  ~~~\n  ``` the quick brown fox jumps over the lazy dog\n  ~~~\n"
                        "| the quick brown fox | jumps over the lazy dog |")))
      (expect (reviewnator-magit--wrap-markdown text 20) :to-equal text))
    (expect (reviewnator-magit--wrap-markdown
             "```\ncode code code code code\n```\nThe quick brown fox jumps" 20)
            :to-equal "```\ncode code code code code\n```\nThe quick brown fox\njumps"))

  (it "closes a fence only with a fence of the same character, as long, with no info string"
    (let ((text (concat "```\n```python\ncode code code code code\n``\n~~~~\n"
                        "code code code code code\n````  \nThe quick brown fox jumps")))
      (expect (reviewnator-magit--wrap-markdown text 20)
              :to-equal (concat "```\n```python\ncode code code code code\n``\n~~~~\n"
                                "code code code code code\n````  \nThe quick brown fox\njumps")))
    (expect (reviewnator-magit--wrap-markdown
             "````\n```\ncode code code code code\n````\ncode code code code code" 20)
            :to-equal "````\n```\ncode code code code code\n````\ncode code code code\ncode"))

  (it "opens a fence only with at most 3 spaces of indent after the quote markers"
    (expect (reviewnator-magit--wrap-markdown
             "    ```\nThe quick brown fox jumps\n> ```\n> code code code code code" 20)
            :to-equal (concat "    ```\nThe quick brown fox\njumps\n"
                              "> ```\n> code code code code code")))

  (it "counts display columns, not characters"
    (expect (reviewnator-magit--wrap-markdown "日本語 日本語 日本語 日本語" 20)
            :to-equal "日本語 日本語 日本語\n日本語")
    (let ((tab-width 8))
      (expect (reviewnator-magit--wrap-markdown "Tab:\tThe quick brown fox" 20)
              :to-equal "Tab:\tThe quick\nbrown fox")))

  (it "continues a list item indented with a tab under its text"
    (let ((tab-width 8))
      (expect (reviewnator-magit--wrap-markdown "\t-\tThe quick brown fox jumps" 32)
              :to-equal "\t-\tThe quick brown\n\t \tfox jumps")))

  (it "leaves a table row in a block quote alone"
    (let ((text "> | the quick brown fox | jumps over the lazy dog |"))
      (expect (reviewnator-magit--wrap-markdown text 20) :to-equal text)))

  (it "splits a word longer than the width at the first space after it"
    (expect (reviewnator-magit--wrap-markdown
             "See https://example.com/a/very/long/link/to/somewhere for it" 20)
            :to-equal "See\nhttps://example.com/a/very/long/link/to/somewhere\nfor it")
    (expect (reviewnator-magit--wrap-markdown "https://example.com/a/very/long/link" 20)
            :to-equal "https://example.com/a/very/long/link"))

  (it "changes no short line and joins no lines"
    (expect (reviewnator-magit--wrap-markdown "Short.\nAlso short.\n\n- item" 20)
            :to-equal "Short.\nAlso short.\n\n- item"))

  (it "makes no empty line from trailing spaces"
    (expect (reviewnator-magit--wrap-markdown "Short words here.        " 20)
            :to-equal "Short words here.        "))

  (it "wraps the current buffer, inserting only plain newlines and spaces"
    (with-temp-buffer
      (insert (propertize "- The quick brown fox jumps" 'face 'bold))
      (reviewnator-magit--wrap-region 20)
      (expect (buffer-string) :to-equal "- The quick brown\n  fox jumps")
      (expect (get-text-property 1 'face) :to-be 'bold)
      (expect (text-properties-at 18) :to-be nil)))

  (it "gives the quote marker of a continuation the face of the first one"
    (with-temp-buffer
      (insert (propertize ">" 'font-lock-face 'shadow) " The quick brown fox jumps")
      (reviewnator-magit--wrap-region 20)
      (expect (buffer-string) :to-equal "> The quick brown\n> fox jumps")
      (expect (get-text-property 19 'font-lock-face) :to-be 'shadow)
      (expect (get-text-property 20 'font-lock-face) :to-be nil))))

(describe "Rendering the description"
  (it "highlights a heading and a bold word with font-lock-face"
    (let ((text (reviewnator-magit--render-description "## Heading\n\nSome **bold** word." 40)))
      (expect (substring-no-properties text)
              :to-equal "  ## Heading\n\n  Some **bold** word.")
      (expect (get-text-property (string-search "Heading" text) 'font-lock-face text)
              :to-be-truthy)
      (expect (get-text-property (string-search "bold" text) 'font-lock-face text)
              :to-be-truthy)))

  (it "keeps no property of markdown-mode but font-lock-face"
    (let* ((text (reviewnator-magit--render-description
                  "## Heading\n\nSome **bold**, `code` and [a link](https://example.com)." 80))
           (properties (cl-loop for pos from 0 below (length text)
                                append (cl-loop for (property _) on (text-properties-at pos text)
                                                by #'cddr collect property))))
      (expect (delete-dups properties) :to-equal '(font-lock-face))))

  (it "gives no face a height, even with scaled headings"
    (require 'markdown-mode)
    (unwind-protect
        (progn
          (markdown-update-header-faces t)
          (let* ((text (reviewnator-magit--render-description "# Big\n\n## Smaller\n\nText." 80))
                 (faces (flatten-tree
                         (cl-loop for pos from 0 below (length text)
                                  collect (get-text-property pos 'font-lock-face text)))))
            (expect (memq 'markdown-header-face-1 faces) :not :to-be-truthy)
            (expect (memq :height faces) :not :to-be-truthy)
            (dolist (face faces)
              (when (and (symbolp face) (facep face))
                (expect (face-attribute face :height nil t) :to-equal 'unspecified)))
            (expect (get-text-property (string-search "Big" text) 'font-lock-face text)
                    :to-be-truthy)))
      (markdown-update-header-faces markdown-header-scaling)))

  (it "lets no height through the inheritance of an anonymous face"
    (require 'markdown-mode)
    (unwind-protect
        (progn
          (markdown-update-header-faces t)
          (let ((face (reviewnator-magit--face-without-height
                       '(:inherit (markdown-header-face-1 bold) :slant italic))))
            (expect (plist-get face :height) :to-be nil)
            (expect (plist-get face :slant) :to-be 'italic)
            (expect (plist-get face :weight) :to-be 'bold)
            (dolist (parent (ensure-list (plist-get face :inherit)))
              (expect (face-attribute parent :height nil t) :to-equal 'unspecified)))
          (expect (reviewnator-magit--face-without-height '(:inherit bold :height 2.0))
                  :to-equal '(:inherit bold)))
      (markdown-update-header-faces markdown-header-scaling)))

  (it "keeps an old-style face, alone or in a list"
    (expect (reviewnator-magit--face-without-height '(foreground-color . "red"))
            :to-equal '(foreground-color . "red"))
    (expect (reviewnator-magit--face-without-height '(bold (background-color . "blue")))
            :to-equal '(bold (background-color . "blue"))))

  (it "does not fail on a face it cannot read"
    (expect (reviewnator-magit--face-without-height '(bold . italic)) :not :to-throw)
    (expect (reviewnator-magit--face-without-height '(:foreground . "red")) :not :to-throw))

  (it "does not wrap a fenced code block"
    (let ((code "(defn the-quick-brown-fox [jumps over the lazy dog] (str jumps over))"))
      (expect (substring-no-properties
               (reviewnator-magit--render-description
                (concat "```clojure\n" code "\n```\nThe quick brown fox jumps") 20))
              :to-equal (concat "  ```clojure\n  " code "\n  ```\n"
                                "  The quick brown fox\n  jumps"))))

  (it "is plain wrapped text without markdown-mode"
    (let ((featurep (symbol-function 'featurep)))
      (spy-on 'featurep :and-call-fake
              (lambda (feature &rest rest)
                (and (not (eq feature 'markdown-mode)) (apply featurep feature rest)))))
    (let ((text (reviewnator-magit--render-description
                 "## Heading\r\n\r\nThe **quick** brown fox jumps" 20)))
      (expect text :to-equal "  ## Heading\n\n  The **quick** brown\n  fox jumps")
      (expect (next-property-change 0 text) :to-be nil))))

(defun reviewnator-magit-test-rendered-quote (text width from to)
  "Return the quote of a region in TEXT rendered at WIDTH columns.
The region starts at the first match of the regexp FROM in the rendered
text and ends at the end of the first match of the regexp TO after it."
  (with-temp-buffer
    (insert (reviewnator-magit--render-description text width t))
    (goto-char (point-min))
    (let ((start (progn (re-search-forward from) (match-beginning 0)))
          (end (progn (re-search-forward to) (match-end 0))))
      (reviewnator-magit--description-region-quote
       start end (reviewnator-magit--description-source text)))))

(describe "Quoting a region of the description"
  (it "gives the source text of a region across a wrapped line, without the added break"
    (expect (reviewnator-magit-test-rendered-quote
             "- The quick brown fox jumps over the lazy dog." 20 "brown" "over")
            :to-equal "brown fox jumps over"))

  (it "starts a region that starts mid-word there"
    (expect (reviewnator-magit-test-rendered-quote
             "The quick brown fox jumps." 40 "ick" "brown")
            :to-equal "ick brown"))

  (it "keeps the markup of a region that holds **bold**"
    (expect (reviewnator-magit-test-rendered-quote
             "Keep **bold** and `code` and [a link](https://example.com)." 80
             "\\*\\*bold" "example.com)")
            :to-equal "**bold** and `code` and [a link](https://example.com)"))

  (it "leaves out the indent and the continuation prefix, and reads CRLF as LF"
    (expect (reviewnator-magit-test-rendered-quote
             "> The quick brown fox jumps\r\n> over the lazy dog." 20
             "^  > The" "lazy")
            :to-equal "> The quick brown fox jumps\n> over the lazy")))

(describe "The lines of the description around a line"
  :var (source)
  (before-each
    (setq source (mapconcat (lambda (n) (format "line %d" n)) (number-sequence 1 10) "\n")))

  (it "is the line and the lines above and below it in the middle of a description"
    (expect (reviewnator-magit--description-lines-around source 5 2)
            :to-equal "line 3\nline 4\nline 5\nline 6\nline 7"))

  (it "is clipped at the start"
    (expect (reviewnator-magit--description-lines-around source 2 2)
            :to-equal "line 1\nline 2\nline 3\nline 4"))

  (it "is clipped at the end"
    (expect (reviewnator-magit--description-lines-around source 9 2)
            :to-equal "line 7\nline 8\nline 9\nline 10"))

  (it "is the first lines for line 1, the line of the heading"
    (expect (reviewnator-magit--description-lines-around source 1 2)
            :to-equal "line 1\nline 2\nline 3"))

  (it "leaves out blank lines at its start and end"
    (expect (reviewnator-magit--description-lines-around "One.\n\nTwo.\n\nThree.\n" 3 1)
            :to-equal "Two.")
    (expect (reviewnator-magit--description-lines-around "One.\n\nTwo." 2 0)
            :to-equal "")))

(describe "The line of the description at a position"
  (it "counts lines of the source, so a long wrapped paragraph is one line"
    (with-temp-buffer
      (let ((text "# Title\n\nThe quick brown fox jumps over the lazy dog.\n\nEnd."))
        (insert (reviewnator-magit--render-description text 20 t))
        (goto-char (point-min))
        (search-forward "lazy")
        (expect (reviewnator-magit--description-line (point)) :to-equal 3)
        ;; The indent of a continuation line, the last part of the paragraph,
        ;; and the blank line after it.
        (expect (reviewnator-magit--description-line (line-beginning-position)) :to-equal 3)
        (forward-line 1)
        (expect (reviewnator-magit--description-line (point)) :to-equal 3)
        (forward-line 1)
        (expect (reviewnator-magit--description-line (point)) :to-equal 4)
        (goto-char (point-max))
        (expect (reviewnator-magit--description-line (point)) :to-equal 5)))))

(describe "The wrap width of the description"
  (it "is the option when it is set"
    (let ((reviewnator-description-fill-column 60))
      (expect (reviewnator-magit--description-width) :to-equal 60)))

  (it "is 80 when no window shows the buffer"
    (let ((reviewnator-description-fill-column nil))
      (with-temp-buffer
        (expect (reviewnator-magit--description-width) :to-equal 80))))

  (it "is the body width of the window minus the indent"
    (let ((reviewnator-description-fill-column nil))
      (with-temp-buffer
        (cl-letf (((symbol-function 'get-buffer-window) (lambda (&rest _) 'a-window))
                  ((symbol-function 'window-body-width) (lambda (&rest _) 100)))
          (expect (reviewnator-magit--description-width) :to-equal 98))))))

(describe "The review status buffer"
  :var (fixture worktree)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (reviewnator-fixture-create))
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-status-fixture-open fixture))))
  (after-each
    (reviewnator-status-fixture-kill-buffers)
    (when fixture (reviewnator-fixture-delete fixture)))

  (it "lists the files to review and the reviewed files, and nothing else"
    (reviewnator-fixture-with-environment
      (reviewnator-fixture-git worktree "add" "-A" "--" "deleted.txt" "other.txt")
      (reviewnator-status-fixture-show worktree)
      (expect reviewnator-status-mode :to-be-truthy)
      (expect (mapcar (lambda (section) (oref section type))
                      (oref magit-root-section children))
              :to-equal '(reviewnator-header reviewnator-description reviewnator-commits
                                           unstaged staged))
      (expect (reviewnator-status-fixture-heading 'unstaged) :to-equal "To review (4)")
      (expect (reviewnator-status-fixture-files 'unstaged)
              :to-equal '("edited.txt" "new-file.txt" "new-unreviewed.txt"
                          "renamed-old.txt -> renamed-new.txt"))
      (expect (reviewnator-status-fixture-heading 'staged) :to-equal "Reviewed (2)")
      (expect (reviewnator-status-fixture-files 'staged)
              :to-equal '("deleted.txt" "other.txt"))
      (expect (oref (reviewnator-status-fixture-section 'staged) hidden) :not :to-be-truthy)))

  (it "shows the header of the review, one fact per line"
    (reviewnator-fixture-with-environment
      (reviewnator-fixture-git worktree "add" "-A" "--" "deleted.txt")
      (reviewnator-status-fixture-show worktree)
      (let ((section (reviewnator-status-fixture-section 'reviewnator-header))
            (tip (reviewnator-fixture-git worktree "rev-parse" "--short" "refs/reviewnator/1/tip")))
        (expect (split-string (buffer-substring-no-properties (oref section start)
                                                              (oref section end))
                              "\n" t)
                :to-equal
                (list "Review:    #1 The fixture pull request"
                      "Author:    Agent"
                      "Kind:      Agent review"
                      "Branch:    feature/the-pr → main"
                      (concat "Tip:       " tip " pr: the part that stays unreviewed")
                      (concat "Link:      " (reviewnator-fixture-link fixture))
                      "Progress:  1 of 6 files reviewed")))))

  (it "opens the link of the pull request with RET on the header"
    (reviewnator-fixture-with-environment
      (spy-on 'browse-url)
      (reviewnator-status-fixture-show worktree)
      (reviewnator-status-fixture-goto (reviewnator-status-fixture-section 'reviewnator-header))
      (reviewnator-status-fixture-press "RET")
      (expect 'browse-url :to-have-been-called-with (reviewnator-fixture-link fixture))))

  (it "shows the description as indented Markdown with its markup, collapsed at start"
    (reviewnator-fixture-with-environment
      (let* ((file (reviewnator-git-state-file worktree))
             (state (reviewnator-git-read-state file)))
        (reviewnator-git-write-state
         file (plist-put state :description "Changes **two** things.\r\n\r\n- one\r\n- two")))
      (reviewnator-status-fixture-show worktree)
      (let ((section (reviewnator-status-fixture-section 'reviewnator-description)))
        (expect (oref section hidden) :to-be-truthy)
        (expect (reviewnator-status-fixture-heading 'reviewnator-description)
                :to-equal "Description")
        (expect (buffer-substring-no-properties (oref section content) (oref section end))
                :to-equal "  Changes **two** things.\n\n  - one\n  - two\n\n"))))

  (it "keeps the highlighting of the description after a redraw with g"
    (reviewnator-fixture-with-environment
      (let* ((file (reviewnator-git-state-file worktree))
             (state (reviewnator-git-read-state file)))
        (reviewnator-git-write-state file (plist-put state :description "## Heading\n\nText.")))
      (reviewnator-status-fixture-show worktree)
      (reviewnator-status-fixture-press "g")
      (let ((section (reviewnator-status-fixture-section 'reviewnator-description)))
        (goto-char (oref section content))
        (search-forward "Heading")
        (expect (get-text-property (match-beginning 0) 'font-lock-face) :to-be-truthy))))

  (it "wraps the description, then indents it"
    (reviewnator-fixture-with-environment
      (let* ((file (reviewnator-git-state-file worktree))
             (state (reviewnator-git-read-state file)))
        (reviewnator-git-write-state
         file (plist-put state :description
                         "The quick brown fox jumps.\r\n\r\n- over the lazy dog today")))
      (let ((reviewnator-description-fill-column 20))
        (reviewnator-status-fixture-show worktree))
      (let ((section (reviewnator-status-fixture-section 'reviewnator-description)))
        (expect (buffer-substring-no-properties (oref section content) (oref section end))
                :to-equal (concat "  The quick brown fox\n  jumps.\n\n"
                                  "  - over the lazy dog\n    today\n\n")))))

  (it "leaves the description out when it is empty"
    (reviewnator-fixture-with-environment
      (let* ((file (reviewnator-git-state-file worktree))
             (state (reviewnator-git-read-state file)))
        (reviewnator-git-write-state file (plist-put state :description " \n")))
      (reviewnator-status-fixture-show worktree)
      (expect (reviewnator-status-fixture-section 'reviewnator-description) :not :to-be-truthy)))

  (it "lists the commits of the pull request oldest first, with their full messages"
    (reviewnator-fixture-with-environment
      (let ((agent (plist-get fixture :agent)))
        (reviewnator-fixture-git agent "commit" "-q" "--allow-empty" "-m" "pr: a third commit"
                               "-m" "Why it is needed.\n\nWhat it leaves out.")
        (reviewnator-fixture-git agent "push" "-q" "origin" (plist-get fixture :source)))
      ;; As a refresh would, move the reviewed commit to the new tip.
      (reviewnator-fixture-git (plist-get fixture :clone) "fetch" "-q" "origin"
                             (format "+refs/heads/%s:refs/reviewnator/1/tip"
                                     (plist-get fixture :source)))
      (reviewnator-status-fixture-show worktree)
      (let* ((section (reviewnator-status-fixture-section 'reviewnator-commits))
             (commits (oref section children))
             (short (lambda (rev) (reviewnator-fixture-git worktree "rev-parse" "--short" rev))))
        (expect (reviewnator-status-fixture-heading 'reviewnator-commits)
                :to-equal "Commits of the pull request (3)")
        (expect (mapcar (lambda (commit) (oref commit type)) commits)
                :to-equal '(commit commit commit))
        (expect (mapcar (lambda (commit)
                          (buffer-substring-no-properties (oref commit start)
                                                          (1- (oref commit content))))
                        commits)
                :to-equal
                (list (concat (funcall short "refs/reviewnator/1/tip~2")
                              " pr: the part that gets reviewed")
                      (concat (funcall short "refs/reviewnator/1/tip~1")
                              " pr: the part that stays unreviewed")
                      (concat (funcall short "refs/reviewnator/1/tip") " pr: a third commit")))
        (expect (oref (car (last commits)) value)
                :to-equal (reviewnator-fixture-git worktree "rev-parse" "refs/reviewnator/1/tip"))
        (expect (oref (car (last commits)) hidden) :not :to-be-truthy)
        (expect (buffer-substring-no-properties (oref (car (last commits)) content)
                                                (oref (car (last commits)) end))
                :to-equal "    Why it is needed.\n\n    What it leaves out.\n"))))

  (it "shows a commit with RET"
    (reviewnator-fixture-with-environment
      (spy-on 'magit-show-commit)
      (reviewnator-status-fixture-show worktree)
      (let ((commit (car (oref (reviewnator-status-fixture-section 'reviewnator-commits)
                               children))))
        (reviewnator-status-fixture-goto commit)
        (reviewnator-status-fixture-press "RET")
        (expect 'magit-show-commit :to-have-been-called)
        (expect (reviewnator-fixture-git worktree "rev-parse"
                                       (car (spy-calls-args-for 'magit-show-commit 0)))
                :to-equal (oref commit value)))))

  (it "turns on by every path that opens Magit in the review worktree"
    (reviewnator-fixture-with-environment
      (let ((default-directory (file-name-as-directory worktree)))
        (magit-status)
        (expect reviewnator-status-mode :to-be-truthy)
        ;; A second `magit-status' runs the major mode again.
        (magit-status)
        (expect reviewnator-status-mode :to-be-truthy)
        (magit-refresh)
        (expect (reviewnator-status-fixture-heading 'unstaged) :to-equal "To review (6)"))))

  (it "leaves the status buffer of other repositories alone"
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show (plist-get fixture :clone))
      (expect reviewnator-status-mode :not :to-be-truthy)
      (expect (local-variable-p 'magit-status-sections-hook) :not :to-be-truthy)))

  (it "shows a new file, a deleted file and a renamed file once"
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (expect (reviewnator-status-fixture-files 'unstaged)
              :to-equal '("deleted.txt" "edited.txt" "new-file.txt" "new-unreviewed.txt"
                          "other.txt" "renamed-old.txt -> renamed-new.txt"))
      (expect (reviewnator-status-fixture-section 'staged) :not :to-be-truthy)
      (let ((text (buffer-substring-no-properties (point-min) (point-max))))
        (expect text :to-match "^new file +new-file\\.txt$")
        (expect text :to-match "^deleted +deleted\\.txt$")
        (expect text :to-match "^renamed +renamed-old\\.txt -> renamed-new\\.txt$"))
      (expect (length (reviewnator-status-fixture-hunks 'unstaged "deleted.txt")) :to-equal 1)
      ;; Only the edited hunk of the renamed file, after the rename line.
      (expect (mapcar (lambda (hunk) (oref hunk value))
                      (reviewnator-status-fixture-hunks 'unstaged "renamed-new.txt"))
              :to-equal '((rename) (nil (12 7) (12 7))))))

  (it "moves a hunk from \"To review\" to \"Reviewed\" with s, and back with u"
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (expect (length (reviewnator-status-fixture-hunks 'unstaged "edited.txt")) :to-equal 3)
      (reviewnator-status-fixture-goto
       (car (reviewnator-status-fixture-hunks 'unstaged "edited.txt")))
      (reviewnator-status-fixture-press "s")
      (expect (length (reviewnator-status-fixture-hunks 'unstaged "edited.txt")) :to-equal 2)
      (expect (length (reviewnator-status-fixture-hunks 'staged "edited.txt")) :to-equal 1)
      (expect (reviewnator-fixture-git worktree "diff" "--cached" "--name-only")
              :to-equal "edited.txt")
      (reviewnator-status-fixture-goto
       (car (reviewnator-status-fixture-hunks 'staged "edited.txt")))
      (reviewnator-status-fixture-press "u")
      (expect (length (reviewnator-status-fixture-hunks 'unstaged "edited.txt")) :to-equal 3)
      (expect (reviewnator-status-fixture-section 'staged) :not :to-be-truthy)))

  (it "stages a hunk of a renamed file, and the rename shows once"
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (reviewnator-status-fixture-goto
       (cadr (reviewnator-status-fixture-hunks 'unstaged "renamed-new.txt")))
      (reviewnator-status-fixture-press "s")
      (expect (reviewnator-status-fixture-files 'staged)
              :to-equal '("renamed-old.txt -> renamed-new.txt"))
      (expect (seq-filter (lambda (file) (string-match-p "renamed" file))
                          (reviewnator-status-fixture-files 'unstaged))
              :to-equal nil)
      (expect (reviewnator-fixture-git worktree "diff" "--name-status" "-M")
              :not :to-match "renamed")))

  (it "stages a renamed file with both of its paths from its heading"
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (reviewnator-status-fixture-goto
       (reviewnator-status-fixture-file-section 'unstaged "renamed-new.txt"))
      (reviewnator-status-fixture-press "s")
      (expect (reviewnator-status-fixture-files 'staged)
              :to-equal '("renamed-old.txt -> renamed-new.txt"))
      (expect (reviewnator-fixture-git worktree "diff" "--cached" "--name-status" "-M")
              :to-match "^R[0-9]+\trenamed-old\\.txt\trenamed-new\\.txt$")))

  (it "keeps a new file a new file with hunks after s and u"
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (reviewnator-status-fixture-goto
       (reviewnator-status-fixture-file-section 'unstaged "new-file.txt"))
      (reviewnator-status-fixture-press "s")
      (expect (reviewnator-status-fixture-files 'staged) :to-equal '("new-file.txt"))
      (expect (member "new-file.txt" (reviewnator-status-fixture-files 'unstaged))
              :not :to-be-truthy)
      (reviewnator-status-fixture-goto
       (reviewnator-status-fixture-file-section 'staged "new-file.txt"))
      (reviewnator-status-fixture-press "u")
      (expect (reviewnator-status-fixture-section 'staged) :not :to-be-truthy)
      (expect (length (reviewnator-status-fixture-hunks 'unstaged "new-file.txt")) :to-equal 1)
      (expect (buffer-substring-no-properties (point-min) (point-max))
              :to-match "^new file +new-file\\.txt$")))

  (it "stages a binary file as a whole"
    (reviewnator-fixture-with-environment
      (let ((coding-system-for-write 'binary))
        (with-temp-file (expand-file-name "image.bin" worktree)
          (set-buffer-multibyte nil)
          (insert (unibyte-string 0 1 2 0 255 0 7))))
      (reviewnator-status-fixture-show worktree)
      (let ((file (reviewnator-status-fixture-file-section 'unstaged "image.bin")))
        (expect (buffer-substring-no-properties (oref file start) (oref file content))
                :to-match "(binary)")
        (reviewnator-status-fixture-goto file))
      (reviewnator-status-fixture-press "s")
      (expect (reviewnator-status-fixture-files 'staged) :to-equal '("image.bin"))
      (expect (member "image.bin" (reviewnator-status-fixture-files 'unstaged))
              :not :to-be-truthy)))

  (it "visits the merge-base blob of a deleted file with C-j"
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (let ((status (current-buffer)))
        (reviewnator-status-fixture-goto
         (car (reviewnator-status-fixture-hunks 'unstaged "deleted.txt")))
        (reviewnator-status-fixture-press "C-j")
        (expect (current-buffer) :not :to-be status)
        (expect magit-blob-mode :to-be-truthy)
        (expect buffer-read-only :to-be-truthy)
        (expect (buffer-substring-no-properties (point-min) (line-end-position))
                :to-equal "deleted line 1")
        (kill-buffer)))))

(defun reviewnator-magit-test-compose (instruction)
  "Type INSTRUCTION in the note compose buffer and save it with C-c C-c."
  (with-current-buffer reviewnator-notes-compose-buffer-name
    (goto-char (point-max))
    (insert instruction)
    (reviewnator-status-fixture-press "C-c C-c")))

(defun reviewnator-magit-test-compose-header ()
  "Return the header text of the note compose buffer."
  (with-current-buffer reviewnator-notes-compose-buffer-name
    (buffer-substring-no-properties (point-min) reviewnator-notes--compose-start)))

(defun reviewnator-magit-test-notes (worktree)
  "Return the stored notes of the review WORKTREE."
  (plist-get (reviewnator-notes-read (reviewnator-git-dir worktree)) :notes))

(defun reviewnator-magit-test-select-line (hunk regexp)
  "Select the line of HUNK that matches REGEXP, from its start to its end."
  (transient-mark-mode 1)
  (goto-char (oref hunk content))
  (re-search-forward regexp (oref hunk end))
  (set-mark (line-beginning-position))
  (goto-char (line-end-position))
  (activate-mark)
  (magit-section-update-highlight))

(defun reviewnator-magit-test-note-sections ()
  "Return the note sections of the \"Review notes\" section."
  (oref (reviewnator-status-fixture-section 'reviewnator-notes) children))

(describe "Review notes in the review status buffer"
  :var (fixture worktree)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (require 'reviewnator)
    (setq fixture (reviewnator-fixture-create))
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-status-fixture-open fixture))))
  (after-each
    (when (get-buffer reviewnator-notes-compose-buffer-name)
      (kill-buffer reviewnator-notes-compose-buffer-name))
    (reviewnator-status-fixture-kill-buffers)
    (when fixture (reviewnator-fixture-delete fixture)))

  (it "starts a note at the right file and line with . on a hunk"
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (reviewnator-status-fixture-goto
       (cadr (reviewnator-status-fixture-hunks 'unstaged "edited.txt")))
      (reviewnator-status-fixture-press ".")
      (expect (reviewnator-magit-test-compose-header)
              :to-match "\\`Note on edited\\.txt:27-33\n.*edited line 27\n")
      (reviewnator-magit-test-compose "Use a constant.\n\nIt repeats.")
      (let ((note (car (reviewnator-magit-test-notes worktree))))
        (expect (length (reviewnator-magit-test-notes worktree)) :to-equal 1)
        (expect (seq-take note 14)
                :to-equal '(:id 1 :origin stock-hunk :side new :file "edited.txt"
                                :old-file nil :status modified :lines (27 . 33)))
        (expect (plist-get note :code)
                :to-equal (mapconcat (lambda (n)
                                       (format "edited line %d%s\n" n
                                               (if (= n 30) " CHANGED BY PR" "")))
                                     (number-sequence 27 33) ""))
        (expect (plist-get note :diff) :to-match "^-edited line 30\n\\+edited line 30 CHANGED")
        (expect (plist-get note :instruction) :to-equal "Use a constant.\n\nIt repeats.")
        (expect (plist-get note :commit)
                :to-equal (reviewnator-fixture-git (plist-get fixture :agent) "rev-parse"
                                                 (plist-get fixture :source)))
        (expect (plist-get note :created)
                :to-match "\\`[0-9]\\{4\\}-[0-9][0-9]-[0-9][0-9]T[0-9:]\\{8\\}[-+][0-9:]+\\'"))
      ;; The section sits after the commits and before "To review", one
      ;; child per note.
      (with-current-buffer (reviewnator-status-fixture-show worktree)
        (expect (mapcar (lambda (section) (oref section type))
                        (oref magit-root-section children))
                :to-equal '(reviewnator-header reviewnator-description reviewnator-commits
                                             reviewnator-notes unstaged))
        (expect (reviewnator-status-fixture-heading 'reviewnator-notes)
                :to-equal "Review notes (1)")
        (let ((note (car (reviewnator-magit-test-note-sections))))
          (expect (oref note value) :to-equal 1)
          (expect (string-trim (buffer-substring-no-properties (oref note start)
                                                               (oref note content)))
                  :to-equal "edited.txt:27-33  Use a constant.")
          (expect (oref note hidden) :to-be-truthy)
          (reviewnator-status-fixture-goto note)
          (reviewnator-status-fixture-press "TAB")
          (expect (oref note hidden) :not :to-be-truthy)
          (expect (buffer-substring-no-properties (oref note content) (oref note end))
                  :to-match "It repeats\\.\n\\(.*\n\\)*.*edited line 30 CHANGED BY PR")))))

  (it "puts a selection of only removed lines on the old side, with the code of HEAD"
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (reviewnator-magit-test-select-line
       (cadr (reviewnator-status-fixture-hunks 'unstaged "edited.txt")) "^-edited line 30$")
      (reviewnator-status-fixture-press ".")
      (expect (reviewnator-magit-test-compose-header)
              :to-match "\\`Note on edited\\.txt:old 30\n")
      (reviewnator-magit-test-compose "Why was this removed?")
      (let ((note (car (reviewnator-magit-test-notes worktree))))
        (expect (seq-take note 14)
                :to-equal '(:id 1 :origin stock-region :side old :file "edited.txt"
                                :old-file nil :status modified :lines (30 . 30)))
        (expect (plist-get note :code) :to-equal "edited line 30\n")
        (expect (plist-get note :diff) :to-equal "-edited line 30\n"))))

  (it "reads old-side lines of a file whose rename is reviewed from its old path"
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (reviewnator-status-fixture-goto
       (car (reviewnator-status-fixture-hunks 'unstaged "renamed-new.txt")))
      (reviewnator-status-fixture-press "s")
      (reviewnator-magit-test-select-line
       (car (reviewnator-status-fixture-hunks 'unstaged "renamed-new.txt"))
       "^-renamed line 15$")
      (reviewnator-status-fixture-press ".")
      (reviewnator-magit-test-compose "Why?")
      (let ((note (car (reviewnator-magit-test-notes worktree))))
        (expect (seq-take note 14)
                :to-equal '(:id 1 :origin stock-region :side old :file "renamed-old.txt"
                                :old-file "renamed-old.txt" :status renamed :lines (15 . 15)))
        (expect (plist-get note :code) :to-equal "renamed line 15\n"))))

  (it "puts a hunk of a deleted file on the old side"
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (reviewnator-status-fixture-goto
       (car (reviewnator-status-fixture-hunks 'unstaged "deleted.txt")))
      (reviewnator-status-fixture-press ".")
      (reviewnator-magit-test-compose "Keep it.")
      (let ((note (car (reviewnator-magit-test-notes worktree))))
        (expect (seq-take note 14)
                :to-equal '(:id 1 :origin stock-hunk :side old :file "deleted.txt"
                                :old-file nil :status deleted :lines (1 . 20)))
        (expect (plist-get note :code) :to-match "\\`deleted line 1\n"))))

  (it "puts a note on the whole file from a file heading and from the rename lines"
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (reviewnator-status-fixture-goto
       (reviewnator-status-fixture-file-section 'unstaged "renamed-new.txt"))
      (reviewnator-status-fixture-press ".")
      (expect (reviewnator-magit-test-compose-header)
              :to-match "\\`Note on renamed-new\\.txt (whole file)\n")
      (reviewnator-magit-test-compose "Why the new name?")
      (reviewnator-status-fixture-goto
       (car (reviewnator-status-fixture-hunks 'unstaged "renamed-new.txt")))
      (reviewnator-status-fixture-press ".")
      (reviewnator-magit-test-compose "Again.")
      (dolist (note (reviewnator-magit-test-notes worktree))
        (expect (seq-subseq note 2 16)
                :to-equal '(:origin file :side new :file "renamed-new.txt"
                                    :old-file "renamed-old.txt" :status renamed
                                    :lines nil :code nil)))))

  (it "visits, edits and deletes the note at point"
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (reviewnator-status-fixture-goto
       (cadr (reviewnator-status-fixture-hunks 'unstaged "edited.txt")))
      (reviewnator-status-fixture-press ".")
      (reviewnator-magit-test-compose "First.")
      (reviewnator-status-fixture-goto
       (car (reviewnator-status-fixture-hunks 'unstaged "deleted.txt")))
      (reviewnator-status-fixture-press ".")
      (reviewnator-magit-test-compose "Second.")
      (let ((status (reviewnator-status-fixture-show worktree)))
        ;; RET visits the code of a new-side note in the worktree.
        (reviewnator-status-fixture-goto (car (reviewnator-magit-test-note-sections)))
        (reviewnator-status-fixture-press "RET")
        (expect buffer-file-name :to-equal (expand-file-name "edited.txt" worktree))
        (expect (line-number-at-pos) :to-equal 27)
        ;; RET opens the old version of an old-side note, read-only.
        (set-buffer status)
        (reviewnator-status-fixture-goto (cadr (reviewnator-magit-test-note-sections)))
        (reviewnator-status-fixture-press "RET")
        (expect magit-buffer-revision :to-be-truthy)
        (expect buffer-read-only :to-be-truthy)
        (expect (buffer-substring-no-properties (line-beginning-position) (line-end-position))
                :to-equal "deleted line 1")
        ;; e edits the instruction in place.
        (set-buffer status)
        (reviewnator-status-fixture-goto (car (reviewnator-magit-test-note-sections)))
        (reviewnator-status-fixture-press "e")
        (with-current-buffer reviewnator-notes-compose-buffer-name
          (expect (buffer-substring-no-properties reviewnator-notes--compose-start (point-max))
                  :to-equal "First.")
          (delete-region reviewnator-notes--compose-start (point-max)))
        (reviewnator-magit-test-compose "First, edited.")
        (expect (mapcar (lambda (note) (plist-get note :instruction))
                        (reviewnator-magit-test-notes worktree))
                :to-equal '("First, edited." "Second."))
        ;; k deletes after confirmation.
        (set-buffer status)
        (spy-on 'y-or-n-p :and-return-value nil)
        (reviewnator-status-fixture-goto (car (reviewnator-magit-test-note-sections)))
        (reviewnator-status-fixture-press "k")
        (expect (length (reviewnator-magit-test-notes worktree)) :to-equal 2)
        (spy-on 'y-or-n-p :and-return-value t)
        (reviewnator-status-fixture-press "k")
        (expect (mapcar (lambda (note) (plist-get note :id))
                        (reviewnator-magit-test-notes worktree))
                :to-equal '(2))
        (expect (reviewnator-status-fixture-heading 'reviewnator-notes)
                :to-equal "Review notes (1)"))))

  (it "lists only the unsent notes, and none without notes"
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (expect (reviewnator-status-fixture-section 'reviewnator-notes) :not :to-be-truthy)
      (reviewnator-notes-write (reviewnator-git-dir worktree)
                             '(:next-id 3 :notes ((:id 1 :file "a" :side new :lines nil
                                                   :instruction "Sent." :sent (:batch 1))
                                                  (:id 2 :file "b" :side new :lines nil
                                                   :instruction "Unsent."))))
      (magit-refresh)
      (expect (reviewnator-status-fixture-heading 'reviewnator-notes)
              :to-equal "Review notes (1)")
      (expect (mapcar (lambda (section) (oref section value))
                      (reviewnator-magit-test-note-sections))
              :to-equal '(2)))))

(defun reviewnator-magit-test-set-description (worktree text)
  "Make TEXT the description of the review WORKTREE in its state file."
  (let* ((file (reviewnator-git-state-file worktree))
         (state (reviewnator-git-read-state file)))
    (reviewnator-git-write-state file (plist-put state :description text))))

(defun reviewnator-magit-test-select (from to)
  "Select from the start of the match of regexp FROM to the end of regexp TO.
Both are searched from the start of the buffer; point ends at the end."
  (transient-mark-mode 1)
  (goto-char (point-min))
  (re-search-forward from)
  (set-mark (match-beginning 0))
  (goto-char (point-min))
  (re-search-forward to)
  (activate-mark)
  (magit-section-update-highlight))

(defconst reviewnator-magit-test-description
  (concat "Line one.\r\n\r\nLine **two** is long enough to wrap twice here.\r\n"
          "Line three.\r\nLine four.\r\nLine five.\r\nLine six.")
  "A description of seven lines whose third line wraps at 20 columns.")

(describe "Description notes and General notes in the review status buffer"
  :var (fixture worktree)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (require 'reviewnator)
    (setq fixture (reviewnator-fixture-create))
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-status-fixture-open fixture))
      (reviewnator-magit-test-set-description worktree reviewnator-magit-test-description)))
  (after-each
    (when (get-buffer reviewnator-notes-compose-buffer-name)
      (kill-buffer reviewnator-notes-compose-buffer-name))
    (reviewnator-status-fixture-kill-buffers)
    (when fixture (reviewnator-fixture-delete fixture)))

  (it "starts a General note with . on the header, a commit and a section heading"
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (reviewnator-status-fixture-goto (reviewnator-status-fixture-section 'reviewnator-header))
      (reviewnator-status-fixture-press ".")
      (expect (reviewnator-magit-test-compose-header)
              :to-equal "Note on Pull request\n\nInstruction for the agent:\n")
      (reviewnator-magit-test-compose "Rename the title.")
      (expect (seq-take (car (reviewnator-magit-test-notes worktree)) 8)
              :to-equal '(:id 1 :origin general :code nil :diff nil))
      (with-current-buffer (reviewnator-status-fixture-show worktree)
        (reviewnator-status-fixture-goto
         (car (oref (reviewnator-status-fixture-section 'reviewnator-commits) children)))
        (reviewnator-status-fixture-press ".")
        (reviewnator-magit-test-compose "Squash this.")
        (reviewnator-status-fixture-goto (reviewnator-status-fixture-section 'unstaged))
        (reviewnator-status-fixture-press ".")
        (reviewnator-magit-test-compose "Split the pull request.")
        (reviewnator-status-fixture-goto (reviewnator-status-fixture-section 'reviewnator-notes))
        (reviewnator-status-fixture-press ".")
        (reviewnator-magit-test-compose "One more."))
      (expect (mapcar (lambda (note) (plist-get note :origin))
                      (reviewnator-magit-test-notes worktree))
              :to-equal '(general general general general))))

  (it "starts a General note with C-u . on a hunk, leaving the region active"
    (reviewnator-fixture-with-environment
      (let ((status (reviewnator-status-fixture-show worktree)))
        (reviewnator-magit-test-select-line
         (cadr (reviewnator-status-fixture-hunks 'unstaged "edited.txt")) "^-edited line 30$")
        (let ((current-prefix-arg '(4)))
          (reviewnator-status-fixture-press "."))
        (expect (with-current-buffer status (region-active-p)) :to-be-truthy)
        (expect (reviewnator-magit-test-compose-header) :to-match "\\`Note on Pull request\n")
        (reviewnator-magit-test-compose "Why?")
        (expect (plist-get (car (reviewnator-magit-test-notes worktree)) :origin)
                :to-be 'general))))

  (it "starts a Description note on the lines around point with . on the description"
    (reviewnator-fixture-with-environment
      (let ((reviewnator-description-fill-column 20))
        (reviewnator-status-fixture-show worktree)
        (let ((section (reviewnator-status-fixture-section 'reviewnator-description)))
          (reviewnator-status-fixture-goto section)
          (magit-section-show section)
          ;; Line 4 of the source, after the blank line 2 and the wrapped line 3.
          (search-forward "three")
          (reviewnator-status-fixture-press ".")
          (expect (reviewnator-magit-test-compose-header)
                  :to-match "\\`Note on Description\n  │ Line \\*\\*two\\*\\* is")
          (reviewnator-magit-test-compose "Say why.")
          (expect (seq-take (car (reviewnator-magit-test-notes worktree)) 6)
                  :to-equal '(:id 1 :origin description
                                  :quote "Line **two** is long enough to wrap twice here.
Line three.
Line four.
Line five."))
          ;; Point on the heading counts as line 1.
          (reviewnator-status-fixture-goto
           (reviewnator-status-fixture-section 'reviewnator-description))
          (reviewnator-status-fixture-press ".")
          (reviewnator-magit-test-compose "Heading.")
          (expect (plist-get (cadr (reviewnator-magit-test-notes worktree)) :quote)
                  :to-equal "Line one.\n\nLine **two** is long enough to wrap twice here.")))))

  (it "quotes the selected Markdown of a region in the description"
    (reviewnator-fixture-with-environment
      (let ((reviewnator-description-fill-column 20))
        (reviewnator-status-fixture-show worktree)
        (magit-section-show (reviewnator-status-fixture-section 'reviewnator-description))
        (reviewnator-magit-test-select "\\*\\*two" "twice")
        (reviewnator-status-fixture-press ".")
        (reviewnator-magit-test-compose "Shorter.")
        (expect (plist-get (car (reviewnator-magit-test-notes worktree)) :quote)
                :to-equal "**two** is long enough to wrap twice"))))

  (it "refuses a region that reaches from the description into the commits"
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (magit-section-show (reviewnator-status-fixture-section 'reviewnator-description))
      (reviewnator-magit-test-select "four" "Commits of the pull request")
      (expect (reviewnator-status-fixture-press ".")
              :to-throw 'user-error '("Select text inside the description"))
      (expect (get-buffer reviewnator-notes-compose-buffer-name) :not :to-be-truthy)
      (expect (reviewnator-magit-test-notes worktree) :to-be nil)))

  (it "shows both kinds in Review notes and Sent notes, and adds no overlays"
    (reviewnator-fixture-with-environment
      (reviewnator-notes-write
       (reviewnator-git-dir worktree)
       (list :next-id 5
             :notes (list (list :id 1 :origin 'general :code nil :diff nil
                                :instruction "Rename the title.\nIt says too little.")
                          (list :id 2 :origin 'description :quote "Line one.\n\nLine four."
                                :code nil :diff nil :instruction "Use the default.")
                          (list :id 3 :origin 'general :instruction "Sent title."
                                :sent '(:batch 1 :number 1 :time "2026-12-17T10:00:00+01:00"
                                               :target copied :target-title "copied"))
                          (list :id 4 :origin 'description :quote "Line six."
                                :instruction "Sent description."
                                :sent '(:batch 1 :number 2 :time "2026-12-17T10:00:00+01:00"
                                               :target copied :target-title "copied")))))
      (let ((reviewnator-show-notes-under-code t))
        (with-current-buffer (reviewnator-status-fixture-show worktree)
          (let ((notes (reviewnator-magit-test-note-sections)))
            (expect (mapcar #'reviewnator-magit-test-section-heading notes)
                    :to-equal '("Pull request  Rename the title."
                                "Description  Use the default."))
            (expect (buffer-substring-no-properties (oref (car notes) content)
                                                    (oref (car notes) end))
                    :to-equal "    Rename the title.\n    It says too little.\n")
            (expect (buffer-substring-no-properties (oref (cadr notes) content)
                                                    (oref (cadr notes) end))
                    :to-equal "    Use the default.\n    > Line one.\n    >\n    > Line four.\n"))
          (expect (mapcar #'reviewnator-magit-test-section-heading
                          (oref (car (reviewnator-magit-test-batches)) children))
                  :to-equal '("1. Pull request  Sent title." "2. Description  Sent description."))
          (expect reviewnator-notes--overlays :to-be nil)
          (expect (seq-some (lambda (overlay) (overlay-get overlay 'reviewnator-note))
                            (overlays-in (point-min) (point-max)))
                  :not :to-be-truthy)))))

  (it "visits the header for a General note and the quote for a Description note with RET"
    (reviewnator-fixture-with-environment
      (reviewnator-notes-write
       (reviewnator-git-dir worktree)
       (list :next-id 4
             :notes (list (list :id 1 :origin 'general :instruction "Title.")
                          (list :id 2 :origin 'description
                                :quote "two** is long enough to wrap"
                                :instruction "Quote.")
                          (list :id 3 :origin 'description :quote "Not in it."
                                :instruction "Gone."))))
      (let ((reviewnator-description-fill-column 20))
        (with-current-buffer (reviewnator-status-fixture-show worktree)
          (reviewnator-status-fixture-goto (car (reviewnator-magit-test-note-sections)))
          (reviewnator-status-fixture-press "RET")
          (expect (point) :to-equal
                  (marker-position
                   (oref (reviewnator-status-fixture-section 'reviewnator-header) start)))
          (reviewnator-status-fixture-goto (cadr (reviewnator-magit-test-note-sections)))
          (reviewnator-status-fixture-press "RET")
          (let ((section (reviewnator-status-fixture-section 'reviewnator-description)))
            (expect (oref section hidden) :not :to-be-truthy)
            (expect (buffer-substring-no-properties (point) (line-end-position))
                    :to-equal "two** is long"))
          (reviewnator-status-fixture-goto (caddr (reviewnator-magit-test-note-sections)))
          (reviewnator-status-fixture-press "RET")
          (expect (point) :to-equal
                  (marker-position
                   (oref (reviewnator-status-fixture-section 'reviewnator-description) start)))))))

  (it "edits only the instruction of a Description note with e"
    (reviewnator-fixture-with-environment
      (reviewnator-notes-write
       (reviewnator-git-dir worktree)
       (list :next-id 2 :notes (list (list :id 1 :origin 'description :quote "Line six."
                                           :instruction "Old."))))
      (with-current-buffer (reviewnator-status-fixture-show worktree)
        (reviewnator-status-fixture-goto (car (reviewnator-magit-test-note-sections)))
        (reviewnator-status-fixture-press "e")
        (expect (reviewnator-magit-test-compose-header)
                :to-equal "Note on Description\n  │ Line six.\n\nInstruction for the agent:\n")
        (with-current-buffer reviewnator-notes-compose-buffer-name
          (delete-region reviewnator-notes--compose-start (point-max)))
        (reviewnator-magit-test-compose "New.")
        (expect (reviewnator-magit-test-notes worktree)
                :to-equal '((:id 1 :origin description :quote "Line six."
                                 :instruction "New.")))))))

(defun reviewnator-magit-test-chunks (type file)
  "Return the difftastic chunk sections of FILE in the section of TYPE."
  (seq-filter (lambda (child) (eq (oref child type) 'magit-difftastic-hunk))
              (oref (reviewnator-status-fixture-file-section type file) children)))

(defun reviewnator-magit-test-difftastic (type file)
  "Switch FILE in the section of TYPE to difftastic with C-c C-d.
Return its chunk sections."
  (reviewnator-status-fixture-goto (reviewnator-status-fixture-file-section type file))
  (reviewnator-status-fixture-press "C-c C-d")
  (reviewnator-magit-test-chunks type file))

(defun reviewnator-magit-test-select-row (section regexp)
  "Select the row of SECTION that matches REGEXP, from its start to its end."
  (transient-mark-mode 1)
  (goto-char (oref section content))
  (re-search-forward regexp (oref section end))
  (set-mark (line-beginning-position))
  (goto-char (line-end-position))
  (activate-mark)
  (magit-section-update-highlight))

(defun reviewnator-magit-test-chunk-matching (file regexp)
  "Return the difftastic chunk of FILE in \"To review\" whose text matches REGEXP."
  (seq-find (lambda (chunk)
              (string-match-p regexp (buffer-substring-no-properties (oref chunk start)
                                                                     (oref chunk end))))
            (reviewnator-magit-test-chunks 'unstaged file)))

(defun reviewnator-magit-test-log-lines ()
  "Return the lines of `*reviewnator-log*', or nil when it does not exist."
  (when-let* ((buffer (get-buffer reviewnator-git-log-buffer)))
    (with-current-buffer buffer
      (split-string (buffer-string) "\n" t))))

(defun reviewnator-magit-test-assume-difft ()
  "Skip the current spec unless git is new enough and difft is installed.
An `assume' in `before-each' does not stop buttercup from running the
spec body, so each spec that needs difft calls this first."
  (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
  (assume (executable-find "difft") "difft is not installed"))

(describe "Difftastic in the review sections"
  :var (fixture worktree rendering lazy)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (assume (executable-find "difft") "difft is not installed")
    (require 'reviewnator)
    (setq rendering magit-difftastic-default-rendering
          lazy magit-difftastic-lazy)
    ;; The user's settings: stock by default.  Eager rendering, so that a
    ;; test sees the chunks without waiting.
    (set-default 'magit-difftastic-default-rendering 'stock)
    (set-default 'magit-difftastic-lazy nil)
    (magit-difftastic-mode 1)
    (setq fixture (reviewnator-fixture-create))
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-status-fixture-open fixture))))
  (after-each
    (when (get-buffer reviewnator-notes-compose-buffer-name)
      (kill-buffer reviewnator-notes-compose-buffer-name))
    (reviewnator-status-fixture-kill-buffers)
    (magit-difftastic-mode -1)
    (set-default 'magit-difftastic-default-rendering rendering)
    (set-default 'magit-difftastic-lazy lazy)
    (when fixture (reviewnator-fixture-delete fixture)))

  (it "renders a file switched with C-c C-d as difftastic, and the others stock"
    (reviewnator-magit-test-assume-difft)
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (expect (reviewnator-magit-test-chunks 'unstaged "edited.txt") :not :to-be-truthy)
      (expect (length (reviewnator-magit-test-difftastic 'unstaged "edited.txt")) :to-equal 3)
      (expect (reviewnator-status-fixture-heading 'unstaged) :to-equal "To review (6)")
      (expect (reviewnator-status-fixture-files 'unstaged)
              :to-equal '("deleted.txt" "edited.txt" "new-file.txt" "new-unreviewed.txt"
                          "other.txt" "renamed-old.txt -> renamed-new.txt"))
      (expect (length (reviewnator-status-fixture-hunks 'unstaged "other.txt")) :to-equal 2)
      ;; Stock files keep the review's own diff: a new file shows once.
      (expect (buffer-substring-no-properties (point-min) (point-max))
              :to-match "^new file +new-file\\.txt$")))

  (it "renders every file with difftastic after C-u C-c C-d"
    (reviewnator-magit-test-assume-difft)
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (reviewnator-status-fixture-goto
       (reviewnator-status-fixture-file-section 'unstaged "other.txt"))
      (let ((current-prefix-arg '(4)))
        (reviewnator-status-fixture-press "C-c C-d"))
      (expect (reviewnator-status-fixture-hunks 'unstaged "other.txt") :not :to-be-truthy)
      (expect (length (reviewnator-magit-test-chunks 'unstaged "other.txt")) :to-equal 2)
      (expect (length (reviewnator-magit-test-chunks 'unstaged "edited.txt")) :to-equal 3)))

  (it "stages a difftastic chunk of a plain modified file with s"
    (reviewnator-magit-test-assume-difft)
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (reviewnator-status-fixture-goto
       (car (reviewnator-magit-test-difftastic 'unstaged "edited.txt")))
      (reviewnator-status-fixture-press "s")
      (expect (reviewnator-fixture-git worktree "diff" "--cached" "--name-only")
              :to-equal "edited.txt")
      (expect (reviewnator-fixture-git worktree "diff" "--cached" "-U0")
              :to-match "^\\+edited line 5 CHANGED BY PR$")
      (expect (length (reviewnator-magit-test-chunks 'unstaged "edited.txt")) :to-equal 2)
      (expect (length (reviewnator-magit-test-chunks 'staged "edited.txt")) :to-equal 1)))

  (it "stages only the selected rows of a difftastic chunk"
    (reviewnator-magit-test-assume-difft)
    (reviewnator-fixture-with-environment
      (reviewnator-fixture-change-line (expand-file-name "edited.txt" worktree)
                                     "edited" 7 "ALSO CHANGED")
      (reviewnator-status-fixture-show worktree)
      (reviewnator-magit-test-select-row
       (car (reviewnator-magit-test-difftastic 'unstaged "edited.txt")) "ALSO CHANGED")
      (reviewnator-status-fixture-press "s")
      (let ((staged (reviewnator-fixture-git worktree "diff" "--cached" "-U0")))
        (expect staged :to-match "^\\+edited line 7 ALSO CHANGED$")
        (expect staged :not :to-match "line 5"))))

  (it "stages a difftastic chunk of a renamed file, rename included"
    (reviewnator-magit-test-assume-difft)
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (reviewnator-status-fixture-goto
       (car (reviewnator-magit-test-difftastic 'unstaged "renamed-new.txt")))
      (reviewnator-status-fixture-press "s")
      (expect (reviewnator-fixture-git worktree "diff" "--cached" "--name-status" "-M")
              :to-match "^R[0-9]+\trenamed-old\\.txt\trenamed-new\\.txt$")
      (expect (reviewnator-fixture-git worktree "diff" "--name-status" "-M")
              :not :to-match "renamed")))

  (it "stages a renamed file with both of its paths from its difftastic heading"
    (reviewnator-magit-test-assume-difft)
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (reviewnator-magit-test-difftastic 'unstaged "renamed-new.txt")
      (reviewnator-status-fixture-goto
       (reviewnator-status-fixture-file-section 'unstaged "renamed-new.txt"))
      (reviewnator-status-fixture-press "s")
      (expect (reviewnator-fixture-git worktree "diff" "--cached" "--name-status" "-M")
              :to-match "^R[0-9]+\trenamed-old\\.txt\trenamed-new\\.txt$")
      (expect (reviewnator-fixture-git worktree "diff" "--name-status" "-M")
              :not :to-match "renamed")))

  (it "writes a difftastic-chunk note with . on a chunk"
    (reviewnator-magit-test-assume-difft)
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (reviewnator-status-fixture-goto
       (cadr (reviewnator-magit-test-difftastic 'unstaged "edited.txt")))
      (reviewnator-status-fixture-press ".")
      (expect (reviewnator-magit-test-compose-header)
              :to-match "\\`Note on edited\\.txt:27-33\n.*edited line 27\n")
      (reviewnator-magit-test-compose "Use a constant.")
      (let ((note (car (reviewnator-magit-test-notes worktree))))
        (expect (seq-take note 14)
                :to-equal '(:id 1 :origin difftastic-chunk :side new :file "edited.txt"
                                :old-file nil :status modified :lines (27 . 33)))
        (expect (plist-get note :diff) :to-be nil)
        (expect (plist-get note :code) :to-match "\\`edited line 27\n"))))

  (it "writes a difftastic-region note on the selected rows, old side for removed rows"
    (reviewnator-magit-test-assume-difft)
    ;; Inline display: in a side-by-side display the parser of difftastic.el
    ;; gives the empty right half of a removed row the number of the row
    ;; above (see the pending test below).
    (reviewnator-fixture-with-environment
      (let ((magit-difftastic-display "inline"))
        (let ((file (expand-file-name "edited.txt" worktree)))
          (with-temp-file file
            (insert-file-contents file)
            (search-forward "edited line 40\n")
            (replace-match "")))
        (let* ((status (reviewnator-status-fixture-show worktree))
               (chunks (reviewnator-magit-test-difftastic 'unstaged "edited.txt")))
          (reviewnator-magit-test-select-row (cadr chunks) "CHANGED BY PR")
          (reviewnator-status-fixture-press ".")
          (reviewnator-magit-test-compose "New side.")
          (set-buffer status)
          (reviewnator-magit-test-select-row
           (reviewnator-magit-test-chunk-matching "edited.txt" "^40 +edited line 40$")
           "^40 +edited line 40$")
          (reviewnator-status-fixture-press ".")
          (reviewnator-magit-test-compose "Old side."))
        (expect (mapcar (lambda (note) (seq-take note 14)) (reviewnator-magit-test-notes worktree))
                :to-equal
                '((:id 1 :origin difftastic-region :side new :file "edited.txt"
                       :old-file nil :status modified :lines (30 . 30))
                  (:id 2 :origin difftastic-region :side old :file "edited.txt"
                       :old-file nil :status modified :lines (40 . 40))))
        (expect (plist-get (cadr (reviewnator-magit-test-notes worktree)) :code)
                :to-equal "edited line 40\n"))))

  (it "writes a note on the whole file from a difftastic heading of a renamed file"
    (reviewnator-magit-test-assume-difft)
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (reviewnator-magit-test-difftastic 'unstaged "renamed-new.txt")
      (reviewnator-status-fixture-goto
       (reviewnator-status-fixture-file-section 'unstaged "renamed-new.txt"))
      (reviewnator-status-fixture-press ".")
      (reviewnator-magit-test-compose "Why the new name?")
      (expect (seq-subseq (car (reviewnator-magit-test-notes worktree)) 2 16)
              :to-equal '(:origin file :side new :file "renamed-new.txt"
                                  :old-file "renamed-old.txt" :status renamed
                                  :lines nil :code nil))))

  (it "gives C-c r i the file and first new line of a difftastic chunk, to review or reviewed"
    (reviewnator-magit-test-assume-difft)
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (reviewnator-status-fixture-goto
       (cadr (reviewnator-magit-test-difftastic 'unstaged "edited.txt")))
      (expect (reviewnator-magit-file-at-point) :to-equal '("edited.txt" . 27))
      (reviewnator-status-fixture-press "s")
      (reviewnator-status-fixture-goto (car (reviewnator-magit-test-chunks 'staged "edited.txt")))
      (expect (reviewnator-magit-file-at-point) :to-equal '("edited.txt" . 27))
      (reviewnator-status-fixture-goto
       (reviewnator-status-fixture-file-section 'unstaged "renamed-new.txt"))
      (expect (reviewnator-magit-file-at-point) :to-equal '("renamed-new.txt"))))

  ;; Pending until the upstream fixes land, one per bug of
  ;; .scratch/magit-difftastic-fixes/.  Turn `xit' into `it' as each lands.

  (xit "renders a new file lazily when the diff also deletes and renames files (bug 01)"
    (reviewnator-fixture-with-environment
      (let ((magit-difftastic-lazy t))
        (reviewnator-status-fixture-show worktree)
        (reviewnator-magit-test-difftastic 'unstaged "new-file.txt")
        (let ((section (reviewnator-status-fixture-file-section 'unstaged "new-file.txt"))
              (tries 0))
          (magit-section-show section)
          (while (and (< tries 50)
                      (text-property-any (point-min) (point-max)
                                         'magit-difftastic-pending t))
            (accept-process-output nil 0.1)
            (setq tries (1+ tries)))
          (setq section (reviewnator-status-fixture-file-section 'unstaged "new-file.txt"))
          (expect (buffer-substring-no-properties (oref section start) (oref section end))
                  :not :to-match "refresh to render")
          (expect (reviewnator-magit-test-chunks 'unstaged "new-file.txt") :to-be-truthy)))))

  (xit "renders a renamed file eagerly as a rename (bug 02)"
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (reviewnator-status-fixture-goto
       (car (reviewnator-magit-test-difftastic 'unstaged "renamed-new.txt")))
      (reviewnator-status-fixture-press ".")
      (expect (reviewnator-magit-test-compose-header)
              :to-match "\\`Note on renamed-new\\.txt:12-18\n")))

  (xit "reads the right line numbers next to code that ends in a number (bug 03)"
    (reviewnator-fixture-with-environment
      (let ((file (expand-file-name "numbers.txt" worktree)))
        (with-temp-file file
          (dotimes (i 30)
            (insert (format "value = %d\n" (* 7 (1+ i))))))
        (reviewnator-fixture-git worktree "add" "--" "numbers.txt")
        (reviewnator-fixture-replace-line file "value = 140" "value = 140 + 1"))
      (reviewnator-status-fixture-show worktree)
      (reviewnator-status-fixture-goto
       (car (reviewnator-magit-test-difftastic 'unstaged "numbers.txt")))
      (reviewnator-status-fixture-press ".")
      (expect (reviewnator-magit-test-compose-header)
              :to-match "\\`Note on numbers\\.txt:17-23\n")))

  (xit "unstages a difftastic chunk of a renamed file and keeps the rename (bug 04)"
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (reviewnator-status-fixture-goto
       (car (reviewnator-magit-test-difftastic 'unstaged "renamed-new.txt")))
      (reviewnator-status-fixture-press "s")
      (reviewnator-status-fixture-goto
       (car (reviewnator-magit-test-chunks 'staged "renamed-new.txt")))
      (reviewnator-status-fixture-press "u")
      (expect (reviewnator-fixture-git worktree "diff" "--cached" "--name-status" "-M")
              :to-match "^R[0-9]+\trenamed-old\\.txt\trenamed-new\\.txt$")
      (expect (reviewnator-fixture-git worktree "diff" "--cached" "-M")
              :not :to-match "CHANGED BY PR")))

  (xit "puts a selected removed row of a side-by-side chunk on the old side (parser, not filed)"
    ;; difftastic.el's side-by-side parser gives the empty right half (`..')
    ;; of a removed row the right number of the row above.
    (reviewnator-fixture-with-environment
      (let ((file (expand-file-name "edited.txt" worktree)))
        (with-temp-file file
          (insert-file-contents file)
          (search-forward "edited line 40\n")
          (replace-match "")))
      (reviewnator-status-fixture-show worktree)
      (reviewnator-magit-test-difftastic 'unstaged "edited.txt")
      (reviewnator-magit-test-select-row
       (reviewnator-magit-test-chunk-matching "edited.txt" "^40 edited line 40 ")
       "^40 edited line 40 ")
      (reviewnator-status-fixture-press ".")
      (expect (reviewnator-magit-test-compose-header)
              :to-match "\\`Note on edited\\.txt:old 40\n")))

  (it "renders stock diffs and logs one line when a magit-difftastic internal changed"
    (reviewnator-magit-test-assume-difft)
    (reviewnator-fixture-with-environment
      (cl-letf (((symbol-function 'magit-difftastic--first-chunk) (lambda () nil)))
        (when (get-buffer reviewnator-git-log-buffer)
          (kill-buffer reviewnator-git-log-buffer))
        (reviewnator-magit-check-internals)
        (expect (length (reviewnator-magit-test-log-lines)) :to-equal 1)
        (expect (car (reviewnator-magit-test-log-lines))
                :to-match "magit-difftastic--first-chunk.*stock diffs")
        (reviewnator-status-fixture-show worktree)
        (expect (reviewnator-magit-test-difftastic 'unstaged "edited.txt") :not :to-be-truthy)
        (expect (length (reviewnator-status-fixture-hunks 'unstaged "edited.txt"))
                :to-equal 3))))

  (it "logs one line when magit-difftastic is not loaded"
    (let ((featurep (symbol-function 'featurep)))
      (spy-on 'featurep :and-call-fake
              (lambda (feature &optional subfeature)
                (and (not (eq feature 'magit-difftastic))
                     (funcall featurep feature subfeature))))
      (when (get-buffer reviewnator-git-log-buffer)
        (kill-buffer reviewnator-git-log-buffer))
      (expect (reviewnator-magit-difftastic-available-p) :not :to-be-truthy)
      (reviewnator-magit-check-internals)
      (expect (length (reviewnator-magit-test-log-lines)) :to-equal 1)
      (expect (car (reviewnator-magit-test-log-lines))
              :to-match "magit-difftastic is not loaded.*stock diffs"))))

(describe "The review menu"
  (it "opens from C-c r in the review status buffer and offers reviewnator-open"
    (require 'reviewnator)
    (with-temp-buffer
      (reviewnator-status-mode 1)
      (expect (key-binding (kbd "C-c r")) :to-be 'reviewnator-menu))
    (expect (plist-get (cdr (transient-get-suffix 'reviewnator-menu "o")) :command)
            :to-be 'reviewnator-open))

  (it "offers the note commands in its Notes group"
    (require 'reviewnator)
    (dolist (entry '(("n" . reviewnator-note-new) ("N" . reviewnator-note-new-general)
                     ("e" . reviewnator-note-edit) ("k" . reviewnator-note-delete)
                     ("v" . reviewnator-note-visit)))
      (expect (plist-get (cdr (transient-get-suffix 'reviewnator-menu (car entry))) :command)
              :to-be (cdr entry))))

  (it "has the groups and keys of the spec, in its order"
    (require 'reviewnator)
    (expect (reviewnator-magit-test-menu-layout)
            :to-equal '("Notes" "n" "N" "e" "k" "v" "r"
                        "Review" "g" "u" "t" "i" "a" "s" "V" "o" "f"))))

(defun reviewnator-magit-test-menu-layout ()
  "Return the group names and keys of `reviewnator-menu', in menu order."
  (let (found)
    (named-let walk ((tree (get 'reviewnator-menu 'transient--layout)))
      (cond
       ((vectorp tree) (walk (append tree nil)))
       ((consp tree)
        (while (consp tree)
          (if (and (memq (car tree) '(:key :description)) (stringp (car-safe (cdr tree))))
              (progn (push (cadr tree) found)
                     (setq tree (cddr tree)))
            (walk (car tree))
            (setq tree (cdr tree)))))))
    (seq-filter (lambda (text) (or (member text '("Notes" "Review")) (= (length text) 1)))
                (nreverse found))))

(describe "The list of internals"
  (it "has every internal bound with the expected arity"
    (require 'eca)
    (dolist (entry reviewnator-magit-internals)
      ;; MELPA eca lacks the hook until the eca-emacs PR merges; see
      ;; test/reviewnator-chat-test.el.
      (unless (eq (nth 1 entry) 'eca-chat-compose-sent-functions)
        (expect (cons (nth 1 entry) (reviewnator-magit-internal-ok-p entry))
                :to-equal (cons (nth 1 entry) t)))))

  (it "lists the magit-difftastic internals that the review sections call"
    (expect (mapcar #'cadr (seq-filter (lambda (entry) (eq (car entry) 'magit-difftastic))
                                       reviewnator-magit-internals))
            :to-have-same-items-as
            '(magit-difftastic--stock-default-p
              magit-difftastic--insert-file-sections
              magit-difftastic--context-unstaged
              magit-difftastic--context-staged
              magit-difftastic--first-chunk
              magit-difftastic--region-active-p
              magit-difftastic--region-selected-lines
              magit-difftastic--chunk-displayed-lines))
    (expect (assq 'magit-difftastic--git-diff-raw
                  (mapcar #'cdr reviewnator-magit-internals))
            :not :to-be-truthy))

  (it "names a changed Magit internal in a user-error"
    (cl-letf (((symbol-function 'magit--git-wash) (lambda (washer) washer)))
      (expect (reviewnator-magit-check-internals)
              :to-throw 'user-error
              '("Magit internals that reviewnator needs are missing or changed: \
magit--git-wash")))))

(describe "Submitting review notes by copying them as Markdown"
  :var (fixture worktree)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (require 'reviewnator)
    (setq fixture (reviewnator-fixture-create))
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-status-fixture-open fixture))))
  (after-each
    (when (get-buffer reviewnator-notes-compose-buffer-name)
      (kill-buffer reviewnator-notes-compose-buffer-name))
    (reviewnator-status-fixture-kill-buffers)
    (when fixture (reviewnator-fixture-delete fixture)))

  (it "copies the unsent notes as one batch, marks them sent, and leaves them out of the next"
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (expect (call-interactively #'reviewnator-submit)
              :to-throw 'user-error '("No unsent review notes"))
      (reviewnator-status-fixture-goto
       (cadr (reviewnator-status-fixture-hunks 'unstaged "edited.txt")))
      (reviewnator-status-fixture-press ".")
      (reviewnator-magit-test-compose "Use a constant.")
      (reviewnator-status-fixture-goto
       (reviewnator-status-fixture-file-section 'unstaged "deleted.txt"))
      (reviewnator-status-fixture-press ".")
      (reviewnator-magit-test-compose "Keep it.")
      (reviewnator-status-fixture-show worktree)
      (call-interactively #'reviewnator-submit)
      (let* ((agent (plist-get fixture :agent))
             (tip (reviewnator-fixture-git agent "rev-parse" (plist-get fixture :source)))
             (base (reviewnator-fixture-git agent "merge-base" (plist-get fixture :source)
                                          (plist-get fixture :destination)))
             (text (current-kill 0)))
        (expect text :to-match
                (concat "\\`"
                        (regexp-quote
                         (format (concat "## Review of PR #%s: The fixture pull request\n\n%s\n"
                                         "Branch: `%s`\nReviewed commit: `%s` (merge-base `%s`)\n\n"
                                         "Fix each note below")
                                 (plist-get fixture :id) (reviewnator-fixture-link fixture)
                                 (plist-get fixture :source)
                                 (substring tip 0 12) (substring base 0 12)))))
        (expect text :to-match
                (regexp-quote (concat "\n### 1. `deleted.txt` (whole file, deleted)\n\n"
                                      "Keep it.\n\n### 2. `edited.txt` L27-33\n\n```diff\n")))
        (expect text :not :to-match (regexp-quote (directory-file-name worktree))))
      (expect (mapcar (lambda (note)
                        (let ((sent (plist-get note :sent)))
                          (list (plist-get note :id) (plist-get sent :batch)
                                (plist-get sent :number) (plist-get sent :target))))
                      (reviewnator-magit-test-notes worktree))
              :to-equal '((1 1 2 copied) (2 1 1 copied)))
      (with-current-buffer (reviewnator-status-fixture-show worktree)
        (expect (reviewnator-status-fixture-section 'reviewnator-notes) :not :to-be-truthy))
      (expect (call-interactively #'reviewnator-submit)
              :to-throw 'user-error '("No unsent review notes"))
      ;; The next batch holds only the new note, with the next batch number.
      (reviewnator-status-fixture-goto
       (car (reviewnator-status-fixture-hunks 'unstaged "other.txt")))
      (reviewnator-status-fixture-press ".")
      (reviewnator-magit-test-compose "Third.")
      (reviewnator-status-fixture-show worktree)
      (call-interactively #'reviewnator-submit)
      (expect (current-kill 0) :to-match "\n### 1\\. `other\\.txt` L[0-9-]+\n")
      (expect (current-kill 0) :not :to-match "### 2\\.")
      (expect (plist-get (plist-get (car (last (reviewnator-magit-test-notes worktree))) :sent)
                         :batch)
              :to-equal 2)))

  (it "first offers to complete or undo an interrupted refresh"
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (spy-on 'reviewnator-check-interrupted)
      (expect (call-interactively #'reviewnator-submit)
              :to-throw 'user-error '("No unsent review notes"))
      (expect 'reviewnator-check-interrupted :to-have-been-called-with
              (file-name-as-directory worktree))))

  (it "is s in the Review group of the menu"
    (expect (plist-get (cdr (transient-get-suffix 'reviewnator-menu "s")) :command)
            :to-be 'reviewnator-submit)))

(defun reviewnator-magit-test-section-heading (section)
  "Return the heading text of SECTION, without properties."
  (string-trim (buffer-substring-no-properties (oref section start) (oref section content))))

(defun reviewnator-magit-test-batches ()
  "Return the batch sections of the \"Sent notes\" section."
  (oref (reviewnator-status-fixture-section 'reviewnator-sent-notes) children))

(defun reviewnator-magit-test-sent (id batch number time title)
  "Return a sent note ID on a.txt, NUMBER in BATCH, sent at TIME to TITLE."
  (list :id id :origin 'file :side 'new :file "a.txt" :old-file nil :status 'modified
        :lines nil :code nil :diff nil :instruction (format "Note %d.\nMore." id)
        :commit "c1"
        :sent (list :batch batch :number number :time time :target 'copied
                    :target-title title)))

(describe "Sent notes in the review status buffer"
  :var (fixture worktree)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (require 'reviewnator)
    (setq fixture (reviewnator-fixture-create))
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-status-fixture-open fixture))))
  (after-each
    (when (get-buffer reviewnator-notes-compose-buffer-name)
      (kill-buffer reviewnator-notes-compose-buffer-name))
    (reviewnator-status-fixture-kill-buffers)
    (when fixture (reviewnator-fixture-delete fixture)))

  (it "groups sent notes by batch after the review notes, newest batch first and open"
    (reviewnator-fixture-with-environment
      (reviewnator-notes-write
       (reviewnator-git-dir worktree)
       (list :next-id 5
             :notes (list (reviewnator-magit-test-sent 1 1 2 "2026-12-16T09:05:00+01:00" "copied")
                          (list :id 2 :origin 'file :side 'new :file "b.txt" :lines nil
                                :instruction "Unsent." :commit "c1")
                          (reviewnator-magit-test-sent 3 2 1 "2026-12-16T14:32:07+01:00"
                                                     "CHM-513 chat")
                          (reviewnator-magit-test-sent 4 1 1 "2026-12-16T09:05:00+01:00"
                                                     "copied"))))
      (with-current-buffer (reviewnator-status-fixture-show worktree)
        (expect (mapcar (lambda (section) (oref section type))
                        (oref magit-root-section children))
                :to-equal '(reviewnator-header reviewnator-description reviewnator-commits
                                             reviewnator-notes reviewnator-sent-notes unstaged))
        (expect (reviewnator-status-fixture-heading 'reviewnator-notes)
                :to-equal "Review notes (1)")
        (expect (reviewnator-status-fixture-heading 'reviewnator-sent-notes)
                :to-equal "Sent notes (3)")
        (let ((batches (reviewnator-magit-test-batches)))
          (expect (mapcar #'reviewnator-magit-test-section-heading batches)
                  :to-equal '("Batch 2 · 14:32 · CHM-513 chat" "Batch 1 · 09:05 · copied"))
          (expect (mapcar (lambda (batch) (and (oref batch hidden) t)) batches)
                  :to-equal '(nil t))
          (expect (mapcar (lambda (note) (oref note value)) (oref (cadr batches) children))
                  :to-equal '(4 1))
          (expect (mapcar #'reviewnator-magit-test-section-heading
                          (oref (cadr batches) children))
                  :to-equal '("1. a.txt (whole file)  Note 4." "2. a.txt (whole file)  Note 1."))
          (expect (reviewnator-magit-note-at-point) :not :to-be-truthy)
          (reviewnator-status-fixture-goto (car (oref (car batches) children)))
          (expect (reviewnator-magit-note-at-point) :to-equal 3)))))

  (it "shows no Sent notes section while no batch was sent"
    (reviewnator-fixture-with-environment
      (reviewnator-notes-write (reviewnator-git-dir worktree)
                             (list :next-id 2 :notes (list (list :id 1 :file "b.txt"
                                                                 :side 'new :lines nil
                                                                 :instruction "Unsent."))))
      (with-current-buffer (reviewnator-status-fixture-show worktree)
        (expect (reviewnator-status-fixture-section 'reviewnator-sent-notes)
                :not :to-be-truthy))))

  (it "edits and reopens a sent note with e; C-c C-k leaves it sent"
    (reviewnator-fixture-with-environment
      (reviewnator-notes-write
       (reviewnator-git-dir worktree)
       (list :next-id 2
             :notes (list (reviewnator-magit-test-sent 1 1 1 "2026-12-16T09:05:00+01:00"
                                                     "copied"))))
      (reviewnator-status-fixture-show worktree)
      (reviewnator-status-fixture-goto (car (oref (car (reviewnator-magit-test-batches)) children)))
      (reviewnator-status-fixture-press "e")
      (with-current-buffer reviewnator-notes-compose-buffer-name
        (reviewnator-status-fixture-press "C-c C-k"))
      (expect (plist-get (car (reviewnator-magit-test-notes worktree)) :sent) :to-be-truthy)
      (with-current-buffer (reviewnator-status-fixture-show worktree)
        (reviewnator-status-fixture-goto
         (car (oref (car (reviewnator-magit-test-batches)) children)))
        (reviewnator-status-fixture-press "e"))
      (with-current-buffer reviewnator-notes-compose-buffer-name
        (delete-region reviewnator-notes--compose-start (point-max)))
      (reviewnator-magit-test-compose "Not fixed yet.")
      (let ((note (car (reviewnator-magit-test-notes worktree))))
        (expect (plist-get note :sent) :not :to-be-truthy)
        (expect (plist-get note :instruction) :to-equal "Not fixed yet.")
        (expect (plist-get note :commit) :to-equal "c1"))
      (with-current-buffer (reviewnator-status-fixture-show worktree)
        (expect (reviewnator-status-fixture-section 'reviewnator-sent-notes) :not :to-be-truthy)
        (expect (reviewnator-status-fixture-heading 'reviewnator-notes)
                :to-equal "Review notes (1)"))))

  (it "visits and deletes a sent note with RET and k"
    (reviewnator-fixture-with-environment
      (reviewnator-notes-write
       (reviewnator-git-dir worktree)
       (list :next-id 2
             :notes (list (plist-put (reviewnator-magit-test-sent
                                      1 1 1 "2026-12-16T09:05:00+01:00" "copied")
                                     :file "edited.txt"))))
      (let ((status (reviewnator-status-fixture-show worktree)))
        (reviewnator-status-fixture-goto
         (car (oref (car (reviewnator-magit-test-batches)) children)))
        (reviewnator-status-fixture-press "RET")
        (expect buffer-file-name :to-equal (expand-file-name "edited.txt" worktree))
        (set-buffer status)
        (spy-on 'y-or-n-p :and-return-value t)
        (reviewnator-status-fixture-press "k")
        (expect 'y-or-n-p :to-have-been-called)
        (expect (reviewnator-magit-test-notes worktree) :to-equal nil))))

  (it "reopens the sent note at point with reviewnator-note-reopen, r in the menu only"
    (reviewnator-fixture-with-environment
      (reviewnator-notes-write
       (reviewnator-git-dir worktree)
       (list :next-id 3
             :notes (list (reviewnator-magit-test-sent 1 1 1 "2026-12-16T09:05:00+01:00" "copied")
                          (reviewnator-magit-test-sent 2 1 2 "2026-12-16T09:05:00+01:00"
                                                     "copied"))))
      (with-current-buffer (reviewnator-status-fixture-show worktree)
        (expect (plist-get (cdr (transient-get-suffix 'reviewnator-menu "r")) :command)
                :to-be 'reviewnator-note-reopen)
        (reviewnator-status-fixture-goto
         (cadr (oref (car (reviewnator-magit-test-batches)) children)))
        (expect (key-binding (kbd "r")) :not :to-be 'reviewnator-note-reopen)
        (spy-on 'reviewnator-check-interrupted :and-call-through)
        (call-interactively #'reviewnator-note-reopen)
        (expect 'reviewnator-check-interrupted :to-have-been-called-with
                (file-name-as-directory worktree)))
      (expect (mapcar (lambda (note) (and (plist-get note :sent) t))
                      (reviewnator-magit-test-notes worktree))
              :to-equal '(t nil))
      (expect (plist-get (cadr (reviewnator-magit-test-notes worktree)) :commit)
              :to-equal "c1")
      (with-current-buffer (reviewnator-status-fixture-show worktree)
        (expect (reviewnator-status-fixture-heading 'reviewnator-sent-notes)
                :to-equal "Sent notes (1)")
        ;; Outside a sent note, it asks among the sent notes only.
        (goto-char (point-min))
        (spy-on 'completing-read :and-call-fake
                (lambda (_prompt choices &rest _) (caar choices)))
        (call-interactively #'reviewnator-note-reopen)
        (expect (reviewnator-magit-test-notes worktree)
                :to-equal (mapcar #'reviewnator-notes-reopened
                                  (list (reviewnator-magit-test-sent
                                         1 1 1 "2026-12-16T09:05:00+01:00" "copied")
                                        (reviewnator-magit-test-sent
                                         2 1 2 "2026-12-16T09:05:00+01:00" "copied"))))
        (expect (call-interactively #'reviewnator-note-reopen)
                :to-throw 'user-error '("This review has no sent notes")))))

  (it "sends a reopened note alone in the next batch"
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (dolist (entry '(("edited.txt" . "First.") ("other.txt" . "Second.")))
        (reviewnator-status-fixture-goto
         (car (reviewnator-status-fixture-hunks 'unstaged (car entry))))
        (reviewnator-status-fixture-press ".")
        (reviewnator-magit-test-compose (cdr entry))
        (reviewnator-status-fixture-show worktree)
        (call-interactively #'reviewnator-submit))
      (with-current-buffer (reviewnator-status-fixture-show worktree)
        (expect (mapcar (lambda (batch)
                          (replace-regexp-in-string
                           "[0-9][0-9]:[0-9][0-9]" "HH:MM"
                           (reviewnator-magit-test-section-heading batch)))
                        (reviewnator-magit-test-batches))
                :to-equal '("Batch 2 · HH:MM · copied" "Batch 1 · HH:MM · copied"))
        (reviewnator-status-fixture-goto
         (car (oref (cadr (reviewnator-magit-test-batches)) children)))
        (call-interactively #'reviewnator-note-reopen))
      (reviewnator-status-fixture-show worktree)
      (call-interactively #'reviewnator-submit)
      (expect (current-kill 0) :to-match "\n### 1\\. `edited\\.txt` L[0-9-]+\n\n")
      (expect (current-kill 0) :not :to-match "### 2\\.")
      (expect (mapcar (lambda (note) (plist-get (plist-get note :sent) :batch))
                      (reviewnator-magit-test-notes worktree))
              :to-equal '(3 2)))))

(provide 'reviewnator-magit-test)
;;; reviewnator-magit-test.el ends here
