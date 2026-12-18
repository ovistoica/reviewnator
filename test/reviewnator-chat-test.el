;;; reviewnator-chat-test.el --- Tests of the target chat -*- lexical-binding: t; -*-

;;; Commentary:

;; The chat list (pure), and sending a batch to the target chat through
;; ECA's compose buffer on a fixture review.  Eask installs MELPA eca, which
;; has no `eca-chat-compose-sent-functions' until the eca-emacs PR merges:
;; the specs bind it themselves for "hook bound", and leave it unbound for
;; the Copy as Markdown fallback.

;;; Code:

(require 'buttercup)
(require 'reviewnator)

(defconst reviewnator-chat-test--link "https://bitbucket.org/ws/kapital/pull-requests/14593"
  "The pull request link of the pure specs.")

(defun reviewnator-chat-test--record (id &rest fields)
  "Return a chat record with ID and FIELDS over neutral defaults."
  (append (list :id id) fields
          (list :title "Other work" :text "" :status 'idle :session "kapital"
                :time 0 :owner nil)))

(defun reviewnator-chat-test--ids (records)
  "Return the ids of RECORDS."
  (mapcar (lambda (record) (plist-get record :id)) records))

(describe "Matching a chat to the pull request"
  (it "matches when the title has the Jira key and the text has the link"
    (expect (reviewnator-chat-match-p
             (reviewnator-chat-test--record
              "a" :title "CHM-513 report currencies"
              :text (concat "Created " reviewnator-chat-test--link " for you"))
             "CHM-513" reviewnator-chat-test--link)
            :to-be-truthy))

  (it "does not match on the Jira key alone, nor on the link alone"
    (expect (reviewnator-chat-match-p
             (reviewnator-chat-test--record "a" :title "CHM-513 report currencies")
             "CHM-513" reviewnator-chat-test--link)
            :not :to-be-truthy)
    (expect (reviewnator-chat-match-p
             (reviewnator-chat-test--record "a" :title "Handoff"
                                          :text reviewnator-chat-test--link)
             "CHM-513" reviewnator-chat-test--link)
            :not :to-be-truthy))

  (it "matches the link with a path, a query or a fragment after it, either side"
    (dolist (text (list (concat reviewnator-chat-test--link "/diff")
                        (concat reviewnator-chat-test--link "?tab=diff")
                        (concat "see " reviewnator-chat-test--link "#comment-1 there")))
      (expect (reviewnator-chat-match-p
               (reviewnator-chat-test--record "a" :title "CHM-513 work" :text text)
               "CHM-513" reviewnator-chat-test--link)
              :to-be-truthy))
    (expect (reviewnator-chat-match-p
             (reviewnator-chat-test--record "a" :title "CHM-513 work"
                                          :text reviewnator-chat-test--link)
             "CHM-513" (concat reviewnator-chat-test--link "/diff?x=1#y"))
            :to-be-truthy))

  (it "does not match the link of another pull request whose id starts the same"
    (expect (reviewnator-chat-match-p
             (reviewnator-chat-test--record
              "a" :title "CHM-513 work" :text (concat reviewnator-chat-test--link "0"))
             "CHM-513" reviewnator-chat-test--link)
            :not :to-be-truthy))

  (it "never matches when the source branch has no Jira key"
    (expect (reviewnator-chat-match-p
             (reviewnator-chat-test--record "a" :title "fix things"
                                          :text reviewnator-chat-test--link)
             nil reviewnator-chat-test--link)
            :not :to-be-truthy)))

(describe "The order of the chat list"
  (it "puts the target chat, then matches, then the clone's session, then the rest"
    (let ((records
           (list (reviewnator-chat-test--record "other" :session "infra" :time 9)
                 (reviewnator-chat-test--record "owner" :owner t :time 8)
                 (reviewnator-chat-test--record
                  "match" :title "CHM-513 work" :text reviewnator-chat-test--link :time 1)
                 (reviewnator-chat-test--record "target" :owner t :time 0))))
      (expect (reviewnator-chat-test--ids
               (reviewnator-chat-order records "target" "CHM-513" reviewnator-chat-test--link))
              :to-equal '("target" "match" "owner" "other"))))

  (it "puts the newest chat first within a group, so a fork's newer match leads"
    (let ((records
           (list (reviewnator-chat-test--record
                  "old" :title "CHM-513 work" :text reviewnator-chat-test--link :time 1)
                 (reviewnator-chat-test--record
                  "fork" :title "CHM-513 work (fork)" :text reviewnator-chat-test--link :time 5)
                 (reviewnator-chat-test--record "o1" :owner t :time 2)
                 (reviewnator-chat-test--record "o2" :owner t :time 3))))
      (expect (reviewnator-chat-test--ids
               (reviewnator-chat-order records nil "CHM-513" reviewnator-chat-test--link))
              :to-equal '("fork" "old" "o2" "o1"))))

  (it "lists a matching target chat once, as the target"
    (let ((records (list (reviewnator-chat-test--record
                          "t" :title "CHM-513" :text reviewnator-chat-test--link))))
      (expect (reviewnator-chat-test--ids
               (reviewnator-chat-order records "t" "CHM-513" reviewnator-chat-test--link))
              :to-equal '("t")))))

(describe "The entries of the chat list"
  (it "read title · session · status, with Copy as Markdown last"
    (let ((records (list (reviewnator-chat-test--record
                          "a" :title "CHM-513 work" :session "kapital" :status 'running
                          :text reviewnator-chat-test--link)
                         (reviewnator-chat-test--record "b" :title "Infra" :session "infra"))))
      (expect (mapcar #'car (reviewnator-chat-choices records nil "CHM-513"
                                                    reviewnator-chat-test--link t))
              :to-equal '("CHM-513 work · kapital · running"
                          "Infra · infra · idle"
                          "Copy as Markdown"))
      (expect (cdar (last (reviewnator-chat-choices records nil "CHM-513"
                                                  reviewnator-chat-test--link t)))
              :to-be 'copy)))

  (it "leaves Copy as Markdown out when asked to"
    (expect (mapcar #'car (reviewnator-chat-choices
                           (list (reviewnator-chat-test--record "b" :title "Infra"))
                           nil nil reviewnator-chat-test--link nil))
            :to-equal '("Infra · kapital · idle")))

  (it "tells apart two entries with the same text by the chat id"
    (expect (mapcar #'car (reviewnator-chat-choices
                           (list (reviewnator-chat-test--record "x" :time 2)
                                 (reviewnator-chat-test--record "y" :time 1))
                           nil nil reviewnator-chat-test--link nil))
            :to-equal '("Other work · kapital · idle"
                        "Other work · kapital · idle · y"))))

;;;; Sending to the target chat

(require 'eca)
(require 'reviewnator-status-fixture
         (expand-file-name "reviewnator-status-fixture"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defvar reviewnator-chat-test--chats nil
  "The fake chat buffers of a spec.")

(defvar reviewnator-chat-test--hook-saved nil
  "The value of `eca-chat-compose-sent-functions' before a spec, or `unbound'.")

(defun reviewnator-chat-test--hook (bound)
  "Make `eca-chat-compose-sent-functions' BOUND or unbound for one spec."
  (setq reviewnator-chat-test--hook-saved
        (if (boundp 'eca-chat-compose-sent-functions)
            (symbol-value 'eca-chat-compose-sent-functions)
          'unbound))
  (if bound
      (set-default 'eca-chat-compose-sent-functions nil)
    (makunbound 'eca-chat-compose-sent-functions)))

(defun reviewnator-chat-test--restore-hook ()
  "Put back `eca-chat-compose-sent-functions' as before the spec."
  (if (eq reviewnator-chat-test--hook-saved 'unbound)
      (makunbound 'eca-chat-compose-sent-functions)
    (set-default 'eca-chat-compose-sent-functions reviewnator-chat-test--hook-saved)))

(defun reviewnator-chat-test--chat (session-id id title &optional text)
  "Return a fake chat buffer of session SESSION-ID with chat ID and TITLE.
TEXT goes above its prompt."
  (let ((buffer (generate-new-buffer (format "*reviewnator-test-chat %s*" id))))
    (with-current-buffer buffer
      (insert (or text "") "\n")
      (eca-chat--insert-prompt-string)
      (setq major-mode 'eca-chat-mode)
      (setq-local eca-chat--id id)
      (setq-local eca-chat--title title)
      (setq-local eca--session-id-cache session-id))
    (push buffer reviewnator-chat-test--chats)
    buffer))

(defun reviewnator-chat-test--session (id folder &rest chats)
  "Add the running fake session ID with FOLDER and CHATS, oldest chat first."
  (let ((session (make-eca--session
                  :id id :status 'started
                  :workspace-folders (list (directory-file-name folder))
                  :chats (reverse (mapcar (lambda (buffer)
                                            (cons (buffer-local-value 'eca-chat--id buffer)
                                                  buffer))
                                          chats)))))
    (setq eca--sessions (append eca--sessions (list (cons id session))))
    session))

(defun reviewnator-chat-test--add-note (worktree instruction)
  "Store a whole-file note on edited.txt of WORKTREE with INSTRUCTION."
  (reviewnator-notes-add (reviewnator-git-dir worktree)
                       (list :origin 'file :side 'new :file "edited.txt" :old-file nil
                             :status 'modified :lines nil :code nil :diff nil
                             :instruction instruction :commit nil)))

(defun reviewnator-chat-test--notes (worktree)
  "Return the stored notes of WORKTREE as (ID INSTRUCTION TARGET TITLE)."
  (mapcar (lambda (note)
            (let ((sent (plist-get note :sent)))
              (list (plist-get note :id) (plist-get note :instruction)
                    (plist-get sent :target) (plist-get sent :target-title))))
          (plist-get (reviewnator-notes-read (reviewnator-git-dir worktree)) :notes)))

(defun reviewnator-chat-test--state (worktree)
  "Return `reviewnator.eld' of WORKTREE."
  (reviewnator-git-read-state (reviewnator-git-state-file worktree)))

(defun reviewnator-chat-test--compose-buffer ()
  "Return the live ECA compose buffer, or nil."
  (seq-find (lambda (buffer)
              (eq (buffer-local-value 'major-mode buffer) 'eca-chat-compose-mode))
            (buffer-list)))

(defun reviewnator-chat-test--send ()
  "Send the compose buffer as the patched `eca-chat-compose-send' does.
It runs `eca-chat-compose-sent-functions' in the compose buffer with the
target chat and the text, then kills the buffer."
  (with-current-buffer (reviewnator-chat-test--compose-buffer)
    (run-hook-with-args 'eca-chat-compose-sent-functions
                        eca-chat-compose--target-buffer (string-trim (buffer-string)))
    (setq eca-chat-compose--original-prompt nil)
    (kill-buffer)))

(describe "Sending a batch to the target chat"
  :var (fixture worktree implementing handoff other choice seen)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (reviewnator-fixture-create)
          eca--sessions nil
          reviewnator-chat-test--chats nil
          choice nil
          seen nil)
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-status-fixture-open fixture))
      (let ((file (reviewnator-git-state-file worktree)))
        (reviewnator-git-write-state
         file (plist-put (reviewnator-git-read-state file) :source "CHM-513-the-pr"))))
    (let ((link (reviewnator-fixture-link fixture)))
      (setq implementing (reviewnator-chat-test--chat 1 "c-impl" "CHM-513 build it"
                                                    (concat "Created " link))
            handoff (reviewnator-chat-test--chat 1 "c-handoff" "Handoff")
            other (reviewnator-chat-test--chat 2 "c-other" "Infra work")))
    (reviewnator-chat-test--session 1 (plist-get fixture :clone) implementing handoff)
    (reviewnator-chat-test--session 2 (expand-file-name "infra" (plist-get fixture :root)) other)
    (with-current-buffer implementing
      (eca-chat--set-prompt "my draft"))
    (spy-on 'completing-read :and-call-fake
            (lambda (prompt collection &rest args)
              (setq seen (list :prompt prompt
                               :entries (all-completions "" collection)
                               :default (nth 4 args)))
              (or choice (nth 4 args))))
    (reviewnator-chat-test--hook t))
  (after-each
    (when-let* ((compose (reviewnator-chat-test--compose-buffer)))
      (kill-buffer compose))
    (mapc #'kill-buffer reviewnator-chat-test--chats)
    (setq eca--sessions nil)
    (reviewnator-chat-test--restore-hook)
    (reviewnator-status-fixture-kill-buffers)
    (when fixture (reviewnator-fixture-delete fixture)))

  (it "lists every chat, the implementing one first, and Copy as Markdown last"
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (reviewnator-chat-test--add-note worktree "First.")
      (call-interactively #'reviewnator-submit)
      (expect (plist-get seen :entries)
              :to-equal '("CHM-513 build it · repo · idle"
                          "Handoff · repo · idle"
                          "Infra work · infra · idle"
                          "Copy as Markdown"))
      (expect (plist-get seen :default) :to-equal "CHM-513 build it · repo · idle")))

  (it "opens the compose buffer with the draft, then the batch, and marks on send"
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (reviewnator-chat-test--add-note worktree "First.")
      (reviewnator-chat-test--add-note worktree "Second.")
      (call-interactively #'reviewnator-submit)
      (let ((compose (reviewnator-chat-test--compose-buffer)))
        (expect compose :to-be-truthy)
        (with-current-buffer compose
          (expect (buffer-string) :to-match "\\`my draft\n\n## Review of PR #1: ")
          (expect (buffer-string) :to-match "First\\.")
          ;; Edits in the compose buffer never reach the stored notes.
          (goto-char (point-min))
          (search-forward "First.")
          (replace-match "Edited."))
        (expect (plist-get (reviewnator-chat-test--state worktree) :target-chat)
                :to-equal "c-impl")
        (expect (plist-get (reviewnator-chat-test--state worktree) :target-chat-title)
                :to-equal "CHM-513 build it")
        (expect (reviewnator-chat-test--notes worktree)
                :to-equal '((1 "First." nil nil) (2 "Second." nil nil)))
        ;; A note written while the compose buffer is open is not in the batch.
        (reviewnator-chat-test--add-note worktree "Third.")
        (reviewnator-chat-test--send)
        (expect (reviewnator-chat-test--notes worktree)
                :to-equal '((1 "First." "c-impl" "CHM-513 build it")
                            (2 "Second." "c-impl" "CHM-513 build it")
                            (3 "Third." nil nil))))))

  (it "marks nothing and gives the draft back on C-c C-k"
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (reviewnator-chat-test--add-note worktree "First.")
      (call-interactively #'reviewnator-submit)
      (with-current-buffer (reviewnator-chat-test--compose-buffer)
        (eca-chat-compose-cancel))
      (expect (reviewnator-chat-test--notes worktree) :to-equal '((1 "First." nil nil)))
      (expect (with-current-buffer implementing (eca-chat--prompt-content))
              :to-equal "my draft")))

  (it "goes straight to the compose buffer while the target chat is open"
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (reviewnator-chat-test--add-note worktree "First.")
      (setq choice "Handoff · repo · idle")
      (call-interactively #'reviewnator-submit)
      (reviewnator-chat-test--send)
      (setq seen nil)
      (reviewnator-chat-test--add-note worktree "Second.")
      (call-interactively #'reviewnator-submit)
      (expect seen :not :to-be-truthy)
      (expect (buffer-local-value 'eca-chat-compose--target-buffer
                                  (reviewnator-chat-test--compose-buffer))
              :to-be handoff)))

  (it "shows the list again when the target chat is closed, the old target gone"
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (reviewnator-chat-test--add-note worktree "First.")
      (setq choice "Handoff · repo · idle")
      (call-interactively #'reviewnator-submit)
      (reviewnator-chat-test--send)
      (kill-buffer handoff)
      (setq seen nil choice nil)
      (reviewnator-chat-test--add-note worktree "Second.")
      (call-interactively #'reviewnator-submit)
      (expect (car (plist-get seen :entries)) :to-equal "CHM-513 build it · repo · idle")))

  (it "copies the batch for the Copy as Markdown entry"
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (reviewnator-chat-test--add-note worktree "First.")
      (setq choice "Copy as Markdown")
      (call-interactively #'reviewnator-submit)
      (expect (reviewnator-chat-test--compose-buffer) :not :to-be-truthy)
      (expect (current-kill 0) :to-match "First\\.")
      (expect (reviewnator-chat-test--notes worktree) :to-equal '((1 "First." copied "copied")))))

  (it "copies at once, without a list, when no ECA session runs"
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (setq eca--sessions nil)
      (reviewnator-chat-test--add-note worktree "First.")
      (call-interactively #'reviewnator-submit)
      (expect 'completing-read :not :to-have-been-called)
      (expect (reviewnator-chat-test--notes worktree) :to-equal '((1 "First." copied "copied")))))

  (it "copies at once when ECA has no eca-chat-compose-sent-functions"
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (makunbound 'eca-chat-compose-sent-functions)
      (reviewnator-chat-test--add-note worktree "First.")
      (call-interactively #'reviewnator-submit)
      (expect 'completing-read :not :to-have-been-called)
      (expect (reviewnator-chat-test--compose-buffer) :not :to-be-truthy)
      (expect (reviewnator-chat-test--notes worktree) :to-equal '((1 "First." copied "copied")))))

  (it "copies at once when an ECA internal changed"
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (reviewnator-chat-test--add-note worktree "First.")
      (cl-letf (((symbol-function 'eca--session-remove-workspace-folder) (lambda (_s) nil)))
        (call-interactively #'reviewnator-submit))
      (expect 'completing-read :not :to-have-been-called)
      (expect (reviewnator-chat-test--notes worktree) :to-equal '((1 "First." copied "copied")))))

  (it "attaches the review to a chosen chat without sending, the list without Copy"
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (reviewnator-chat-test--add-note worktree "First.")
      ;; Attach works before the eca-emacs PR lands.
      (makunbound 'eca-chat-compose-sent-functions)
      (setq choice "Handoff · repo · idle")
      (call-interactively #'reviewnator-attach-chat)
      (expect (member "Copy as Markdown" (plist-get seen :entries)) :not :to-be-truthy)
      (expect (plist-get (reviewnator-chat-test--state worktree) :target-chat)
              :to-equal "c-handoff")
      (expect (plist-get (reviewnator-chat-test--state worktree) :target-chat-title)
              :to-equal "Handoff")
      (expect (reviewnator-chat-test--compose-buffer) :not :to-be-truthy)
      (expect (reviewnator-chat-test--notes worktree) :to-equal '((1 "First." nil nil)))))

  (it "attach first offers to complete or undo an interrupted refresh"
    (reviewnator-fixture-with-environment
      (reviewnator-status-fixture-show worktree)
      (spy-on 'reviewnator-check-interrupted)
      (call-interactively #'reviewnator-attach-chat)
      (expect 'reviewnator-check-interrupted :to-have-been-called-with
              (file-name-as-directory worktree))))

  (it "leaves the review in place after finish's Submit first, the notes sent on send"
    (reviewnator-fixture-with-environment
      (spy-on 'yes-or-no-p :and-return-value t)
      (reviewnator-status-fixture-show worktree)
      (reviewnator-chat-test--add-note worktree "First.")
      ;; completing-read takes the defaults: Submit first, then the
      ;; implementing chat.
      (expect (call-interactively #'reviewnator-finish) :to-be nil)
      (expect (reviewnator-chat-test--compose-buffer) :to-be-truthy)
      (expect (reviewnator-chat-test--notes worktree) :to-equal '((1 "First." nil nil)))
      (expect (file-directory-p worktree) :to-be-truthy)
      (reviewnator-chat-test--send)
      (expect (reviewnator-chat-test--notes worktree)
              :to-equal '((1 "First." "c-impl" "CHM-513 build it")))
      (expect (file-directory-p worktree) :to-be-truthy)
      (expect (let ((default-directory worktree)) (magit-get-mode-buffer 'magit-status-mode))
              :to-be-truthy)))

  (it "is a in the Review group of the menu"
    (expect (plist-get (cdr (transient-get-suffix 'reviewnator-menu "a")) :command)
            :to-be 'reviewnator-attach-chat)))

(describe "The ECA internals"
  (it "are listed with what they must be"
    (expect (seq-filter (lambda (entry) (eq (car entry) 'eca)) reviewnator-magit-internals)
            :to-equal '((eca eca-chat-compose-sent-functions variable)
                        (eca eca--sessions variable)
                        (eca eca-chat--id variable)
                        (eca eca--session-workspace-folders (1 . 1))
                        (eca eca--session-remove-workspace-folder (2 . 2)))))

  (it "are as expected in this ECA, the hook only once eca-emacs has it"
    (dolist (entry (seq-filter (lambda (entry) (eq (car entry) 'eca))
                               reviewnator-magit-internals))
      (unless (eq (nth 1 entry) 'eca-chat-compose-sent-functions)
        (expect (cons (nth 1 entry) (reviewnator-magit-internal-ok-p entry))
                :to-equal (cons (nth 1 entry) t))))))

(provide 'reviewnator-chat-test)
;;; reviewnator-chat-test.el ends here
