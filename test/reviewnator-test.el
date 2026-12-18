;;; reviewnator-test.el --- Tests of the reviewnator commands -*- lexical-binding: t; -*-

;;; Commentary:

;; `reviewnator-open' against the git fixture, with `bkt' replaced by a spy on
;; `reviewnator-bitbucket--api' and the Magit buffer by a spy on
;; `reviewnator-magit-show'.  Skipped below git 2.43.

;;; Code:

(require 'buttercup)
(require 'reviewnator)
(require 'reviewnator-fixture
         (expand-file-name "reviewnator-fixture"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defvar projectile-known-projects)

(describe "reviewnator-candidate-text"
  (it "names the id, the title, the repository and the unsent notes"
    (expect (reviewnator-candidate-text
             '(:id 14593 :title "Change report part currencies" :repo "kapital" :notes 3))
            :to-equal "#14593 · Change report part currencies · kapital · 3 notes"))

  (it "counts one note in the singular and no notes as 0"
    (expect (reviewnator-candidate-text '(:id 7 :title "T" :repo "r" :notes 1))
            :to-equal "#7 · T · r · 1 note")
    (expect (reviewnator-candidate-text '(:id 7 :title "T" :repo "r" :notes 0))
            :to-equal "#7 · T · r · 0 notes"))

  (it "says when the worktree is missing"
    (expect (reviewnator-candidate-text
             '(:id 7 :title "T" :repo "r" :notes 2 :missing t))
            :to-equal "#7 · T · r · 2 notes · worktree missing")))

(describe "reviewnator-open"
  :var (fixture clone)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (reviewnator-fixture-create)
          clone (file-name-as-directory (plist-get fixture :clone)))
    (spy-on 'reviewnator-magit-show))
  (after-each
    (when fixture (reviewnator-fixture-delete fixture)))

  (it "opens a new review from a link"
    (reviewnator-fixture-with-environment
      (spy-on 'reviewnator-bitbucket--api
              :and-return-value (reviewnator-fixture-pull-request fixture))
      (let ((reviewnator-clone-directories `(("fixture/repo" . ,clone)))
            (worktree (reviewnator-git-worktree-directory clone 1)))
        (reviewnator-open (concat (reviewnator-fixture-link fixture) "/diff"))
        (expect 'reviewnator-bitbucket--api
                :to-have-been-called-with "/repositories/fixture/repo/pullrequests/1")
        (expect 'reviewnator-magit-show :to-have-been-called-with worktree)
        (expect (reviewnator-git-read-state (reviewnator-git-state-file worktree))
                :to-equal
                `(:link "https://bitbucket.org/fixture/repo/pull-requests/1"
                  :host bitbucket :kind agent
                  :workspace "fixture" :repo "repo" :id 1 :clone ,clone :remote "origin"
                  :source "feature/the-pr" :destination "main"
                  :title "The fixture pull request" :author "Agent"
                  :description "Changes for the fixture.\n\nSecond paragraph."
                  :state open))
        (expect (reviewnator-fixture-git worktree "diff" "--name-only")
                :to-match "new-unreviewed.txt"))))

  (it "opens no review when a Magit internal is missing or changed"
    (reviewnator-fixture-with-environment
      (spy-on 'reviewnator-bitbucket--api
              :and-return-value (reviewnator-fixture-pull-request fixture))
      (let ((reviewnator-clone-directories `(("fixture/repo" . ,clone))))
        (cl-letf (((symbol-function 'magit--git-wash) (lambda (washer) washer)))
          (expect (reviewnator-open (reviewnator-fixture-link fixture))
                  :to-throw 'user-error
                  (list (concat "Magit internals that reviewnator needs are missing or changed: "
                                "magit--git-wash"))))
        (expect 'reviewnator-bitbucket--api :not :to-have-been-called)
        (expect (file-exists-p (reviewnator-git-worktree-directory clone 1))
                :not :to-be-truthy))))

  (it "refuses text that is not a pull request link"
    (spy-on 'reviewnator-bitbucket--api)
    (expect (reviewnator-open "https://bitbucket.org/fixture/repo")
            :to-throw 'user-error
            '("Not a Bitbucket or GitHub pull request link: https://bitbucket.org/fixture/repo"))
    (expect 'reviewnator-bitbucket--api :not :to-have-been-called))

  (it "refuses a pull request from a fork"
    (reviewnator-fixture-with-environment
      (spy-on 'reviewnator-bitbucket--api
              :and-return-value (reviewnator-fixture-pull-request
                                 fixture :full-name "someone/repo"))
      (let ((reviewnator-clone-directories `(("fixture/repo" . ,clone))))
        (expect (reviewnator-open (reviewnator-fixture-link fixture))
                :to-throw 'user-error
                (list (concat "#1 comes from the fork someone/repo. "
                              "reviewnator reviews only branches of fixture/repo.")))
        (expect (file-exists-p (reviewnator-git-worktree-directory clone 1))
                :not :to-be-truthy))))

  (it "refuses a pull request that is not open, merged or declined, naming its state"
    (reviewnator-fixture-with-environment
      (spy-on 'reviewnator-bitbucket--api
              :and-return-value (reviewnator-fixture-pull-request fixture :state "SUPERSEDED"))
      (let ((reviewnator-clone-directories `(("fixture/repo" . ,clone))))
        (expect (reviewnator-open (reviewnator-fixture-link fixture))
                :to-throw 'user-error
                (list (concat "#1 is SUPERSEDED. reviewnator knows only open, merged "
                              "and declined pull requests.")))
        (expect (file-exists-p (reviewnator-git-worktree-directory clone 1))
                :not :to-be-truthy))))

  (it "turns a failed fetch into an error that names its kind"
    (reviewnator-fixture-with-environment
      (spy-on 'reviewnator-bitbucket--api
              :and-return-value (reviewnator-fixture-pull-request fixture :source "gone"))
      (let ((reviewnator-clone-directories `(("fixture/repo" . ,clone))))
        (expect (reviewnator-open (reviewnator-fixture-link fixture))
                :to-throw 'user-error
                '("#1: source branch gone is gone from Bitbucket")))))

  (it "turns a failed Bitbucket request into an error that names its kind"
    (spy-on 'reviewnator-bitbucket--api
            :and-call-fake (lambda (&rest _)
                             (signal 'reviewnator-bitbucket-error
                                     '(:kind timeout :err "bkt timed out after 15 s\n"
                                       :path "/x"))))
    (let ((reviewnator-clone-directories `(("fixture/repo" . ,clone))))
      (expect (reviewnator-open (reviewnator-fixture-link fixture))
              :to-throw 'user-error
              '("#1: Bitbucket request timed out: bkt timed out after 15 s"))))

  (it "refuses a repository without a local clone"
    (spy-on 'reviewnator-bitbucket--api)
    (let ((reviewnator-clone-directories nil)
          (projectile-known-projects (list clone)))
      (expect (reviewnator-open (reviewnator-fixture-link fixture))
              :to-throw 'user-error
              '("No local clone of fixture/repo among Projectile projects"))
      (expect 'reviewnator-bitbucket--api :not :to-have-been-called))))

(describe "reviewnator-open on a review that exists"
  :var (fixture clone worktree link)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (reviewnator-fixture-create)
          clone (file-name-as-directory (plist-get fixture :clone))
          worktree (reviewnator-git-worktree-directory clone 1)
          link (reviewnator-fixture-link fixture))
    (spy-on 'reviewnator-magit-show))
  (after-each
    (when fixture (reviewnator-fixture-delete fixture)))

  (it "opens a second time without a fetch, leaving the index as it is"
    (reviewnator-fixture-with-environment
      (spy-on 'reviewnator-bitbucket--api
              :and-return-value (reviewnator-fixture-pull-request fixture))
      (let ((reviewnator-clone-directories `(("fixture/repo" . ,clone))))
        (reviewnator-open link)
        ;; The reviewer marks a file reviewed; the agent pushes again.
        (reviewnator-fixture-git worktree "add" "new-file.txt")
        (let ((agent (plist-get fixture :agent)))
          (reviewnator-fixture-change-line (expand-file-name "other.txt" agent)
                                         "other" 40 "PUSHED LATER")
          (reviewnator-fixture-git agent "commit" "-q" "-am" "pr: later")
          (reviewnator-fixture-git agent "push" "-q" "origin" "feature/the-pr"))
        (let ((index (reviewnator-fixture-git worktree "ls-files" "--stage"))
              (refs (reviewnator-fixture-git clone "for-each-ref" "refs/reviewnator")))
          (spy-calls-reset 'reviewnator-bitbucket--api)
          (spy-calls-reset 'reviewnator-magit-show)
          (spy-on 'message)
          (reviewnator-open (concat link "/overview"))
          (expect 'reviewnator-bitbucket--api :not :to-have-been-called)
          (expect 'reviewnator-magit-show :to-have-been-called-with
                  (file-name-as-directory worktree))
          (expect (apply #'format (spy-calls-args-for 'message 0))
                  :to-equal "#1: the review exists. R in its status buffer refreshes it.")
          (expect (reviewnator-fixture-git worktree "ls-files" "--stage") :to-equal index)
          (expect (reviewnator-fixture-git worktree "diff" "--cached" "--name-only")
                  :to-equal "new-file.txt")
          (expect (reviewnator-fixture-git clone "for-each-ref" "refs/reviewnator")
                  :to-equal refs)))))

  (it "lists the reviews of every clone in one prompt, and returns to the chosen one"
    (reviewnator-fixture-with-environment
      (spy-on 'reviewnator-bitbucket--api
              :and-return-value (reviewnator-fixture-pull-request fixture))
      (let ((reviewnator-clone-directories nil)
            (projectile-known-projects (list clone (plist-get fixture :agent)))
            (kill-ring nil)
            offered)
        (let ((reviewnator-clone-directories `(("fixture/repo" . ,clone))))
          (reviewnator-open link))
        (spy-calls-reset 'reviewnator-bitbucket--api)
        (spy-on 'completing-read
                :and-call-fake (lambda (_prompt collection &rest _)
                                 (setq offered (all-completions "" collection))
                                 (car offered)))
        (with-temp-buffer
          (call-interactively #'reviewnator-open))
        (expect offered :to-equal '("#1 · The fixture pull request · repo · 0 notes"))
        (expect 'reviewnator-bitbucket--api :not :to-have-been-called)
        (expect 'reviewnator-magit-show :to-have-been-called-with
                (file-name-as-directory worktree)))))

  (it "offers Restore by default for a review whose worktree is missing, and restores it"
    (reviewnator-fixture-with-environment
      (spy-on 'reviewnator-bitbucket--api
              :and-return-value (reviewnator-fixture-pull-request fixture))
      (let ((reviewnator-clone-directories `(("fixture/repo" . ,clone)))
            (kill-ring nil)
            offered)
        (reviewnator-open link)
        (reviewnator-fixture-git worktree "add" "new-file.txt")
        (let ((reviewed (reviewnator-fixture-git worktree "diff" "--cached")))
          (delete-directory worktree t)
          (spy-calls-reset 'reviewnator-magit-show)
          (spy-calls-reset 'reviewnator-bitbucket--api)
          (spy-on 'completing-read
                  :and-call-fake
                  (lambda (prompt collection _predicate _require-match _initial _history
                                  default &rest _)
                    (push (list prompt (all-completions "" collection) default) offered)
                    (if (cdr offered) default (car (all-completions "" collection)))))
          (with-temp-buffer
            (call-interactively #'reviewnator-open))
          (expect (nth 1 (nth 1 offered))
                  :to-equal '("#1 · The fixture pull request · repo · 0 notes · worktree missing"))
          (expect (car offered)
                  :to-equal
                  (list (format "#1: the review worktree %s is missing. %s"
                                (abbreviate-file-name (file-name-as-directory worktree))
                                "Restore it or finish the review (default Restore): ")
                        '("Restore" "Finish") "Restore"))
          (expect 'reviewnator-magit-show :to-have-been-called-with
                  (file-name-as-directory worktree))
          (expect (reviewnator-fixture-git worktree "diff" "--cached") :to-equal reviewed)
          (expect 'reviewnator-bitbucket--api :not :to-have-been-called)))))

  (it "finishes a review whose worktree is missing on Finish"
    (reviewnator-fixture-with-environment
      (spy-on 'reviewnator-bitbucket--api
              :and-return-value (reviewnator-fixture-pull-request fixture))
      (let ((reviewnator-clone-directories `(("fixture/repo" . ,clone))))
        (reviewnator-open link)
        (delete-directory worktree t)
        (spy-calls-reset 'reviewnator-magit-show)
        (spy-on 'completing-read :and-return-value "Finish")
        (spy-on 'reviewnator-finish-review :and-call-through)
        (spy-on 'yes-or-no-p :and-return-value t)
        (reviewnator-open link)
        (expect (plist-get (car (spy-calls-args-for 'reviewnator-finish-review 0)) :missing)
                :to-be-truthy)
        (expect 'yes-or-no-p :to-have-been-called-with
                "Finish review #1 and remove its worktree? ")
        (expect (reviewnator-git-reviews clone) :to-equal nil)
        (expect 'reviewnator-magit-show :not :to-have-been-called))))

  (it "turns a failed restore into an error that names it"
    (reviewnator-fixture-with-environment
      (spy-on 'reviewnator-bitbucket--api
              :and-return-value (reviewnator-fixture-pull-request fixture))
      (let ((reviewnator-clone-directories `(("fixture/repo" . ,clone))))
        (reviewnator-open link)
        (delete-directory worktree t)
        (reviewnator-fixture-git clone "update-ref" "-d" "refs/reviewnator/1/tip")
        (spy-calls-reset 'reviewnator-magit-show)
        (spy-on 'completing-read :and-return-value "Restore")
        (expect (reviewnator-open link)
                :to-throw 'user-error
                '("#1: cannot restore the review worktree: its reviewed commit is gone"))
        (expect 'reviewnator-magit-show :not :to-have-been-called))))

  (it "shows a moved review worktree at its new place"
    (reviewnator-fixture-with-environment
      (spy-on 'reviewnator-bitbucket--api
              :and-return-value (reviewnator-fixture-pull-request fixture))
      (let ((reviewnator-clone-directories `(("fixture/repo" . ,clone)))
            (moved (expand-file-name "repo-worktrees/moved/" (plist-get fixture :root))))
        (reviewnator-open link)
        (rename-file worktree (directory-file-name moved))
        (spy-calls-reset 'reviewnator-magit-show)
        (spy-on 'completing-read)
        (reviewnator-open link)
        (expect 'completing-read :not :to-have-been-called)
        (expect 'reviewnator-magit-show :to-have-been-called-with moved)))))

(describe "The default of the reviewnator-open prompt"
  :var (default)
  (before-each
    (setq default 'unset)
    (spy-on 'completing-read
            :and-call-fake (lambda (_prompt _collection _predicate _require-match
                                            _initial _history def &rest _)
                             (setq default def)
                             "not a link"))
    (spy-on 'reviewnator-list-reviews :and-return-value nil))

  (it "is the pull request link at point"
    (let ((kill-ring '("https://bitbucket.org/ws/repo/pull-requests/2")))
      (with-temp-buffer
        (insert "See https://bitbucket.org/ws/repo/pull-requests/14593/diff for it.")
        (goto-char 20)
        (expect (call-interactively #'reviewnator-open) :to-throw 'user-error))
      (expect default :to-equal "https://bitbucket.org/ws/repo/pull-requests/14593/diff")))

  (it "is else the newest pull request link in the kill ring"
    (let ((kill-ring '("some text"
                       "open https://bitbucket.org/ws/repo/pull-requests/2 please"
                       "https://bitbucket.org/ws/repo/pull-requests/1")))
      (with-temp-buffer
        (insert "https://bitbucket.org/ws/repo")
        (goto-char 5)
        (expect (call-interactively #'reviewnator-open) :to-throw 'user-error))
      (expect default :to-equal "https://bitbucket.org/ws/repo/pull-requests/2")))

  (it "is nil when there is no link"
    (let ((kill-ring '("some text")))
      (with-temp-buffer
        (expect (call-interactively #'reviewnator-open) :to-throw 'user-error))
      (expect default :to-equal nil))))

(describe "Finding the clone among Projectile projects"
  :var (root)
  (before-each
    (setq root (file-name-as-directory (make-temp-file "reviewnator-clones-" t))))
  (after-each (delete-directory root t))

  (it "offers the main clones of the repository, the newest fetch first"
    (reviewnator-fixture-with-environment
      (let ((make-clone
             (lambda (name url fetch-time)
               (let ((dir (file-name-as-directory (expand-file-name name root))))
                 (reviewnator-fixture-git root "init" "-q" dir)
                 (reviewnator-fixture-git dir "remote" "add" "origin" url)
                 (when fetch-time
                   (let ((fetch-head (expand-file-name ".git/FETCH_HEAD" dir)))
                     (with-temp-file fetch-head)
                     (set-file-times fetch-head fetch-time)))
                 dir))))
        (let* ((old (funcall make-clone "old" "git@bitbucket.org:fixture/repo.git" 1000000))
               (new (funcall make-clone "new" "https://bitbucket.org/fixture/repo" 2000000))
               (never (funcall make-clone "never" "git@bitbucket.org:fixture/repo.git" nil))
               (other (funcall make-clone "other" "git@bitbucket.org:fixture/other.git" nil))
               (linked (expand-file-name "linked/" root))
               (projectile-known-projects (list old other new never linked))
               (reviewnator-clone-directories nil)
               offered)
          (make-directory linked)
          (with-temp-file (expand-file-name ".git" linked) (insert "gitdir: " old ".git\n"))
          (spy-on 'completing-read
                  :and-call-fake (lambda (_prompt collection &rest _)
                                   (setq offered (all-completions "" collection))
                                   (car offered)))
          (expect (reviewnator-find-clone "fixture" "repo") :to-equal new)
          (expect (mapcar #'expand-file-name offered) :to-equal (list new old never)))))))

(describe "reviewnator-refresh"
  :var (fixture clone worktree)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (reviewnator-fixture-create)
          clone (plist-get fixture :clone))
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-fixture-open-reviewed fixture)))
    (spy-on 'message))
  (after-each
    (dolist (buffer (buffer-list))
      (when (and (buffer-file-name buffer)
                 (string-prefix-p (plist-get fixture :root) (buffer-file-name buffer)))
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer)))
    (when fixture (reviewnator-fixture-delete fixture)))

  (it "refreshes the review of the current worktree and reports in one message"
    (reviewnator-fixture-with-environment
      (reviewnator-fixture-agent-push fixture 'commit-on-top)
      (spy-on 'reviewnator-bitbucket--api
              :and-return-value (reviewnator-fixture-pull-request fixture))
      (let ((default-directory worktree))
        (reviewnator-refresh))
      (expect 'reviewnator-bitbucket--api
              :to-have-been-called-with "/repositories/fixture/repo/pullrequests/1")
      (expect 'message :to-have-been-called-with
              "%s" "#1 refreshed: 1 new commit; 3 files changed")
      (expect (plist-get (reviewnator-git-read-state (reviewnator-git-state-file worktree))
                         :description)
              :to-equal "Changes for the fixture.\n\nSecond paragraph.")
      (expect (reviewnator-fixture-git worktree "diff" "--name-only")
              :to-match "added-later.txt")))

  (it "reverts unmodified buffers of changed files and kills those of removed files"
    (reviewnator-fixture-with-environment
      (reviewnator-fixture-agent-push fixture 'reviewed-file-deleted)
      (reviewnator-fixture-change-line (expand-file-name "other.txt" (plist-get fixture :agent))
                                     "other" 1 "ALSO IN V2")
      (reviewnator-fixture-git (plist-get fixture :agent) "commit" "-q" "-am" "v2 other")
      (reviewnator-fixture-git (plist-get fixture :agent) "push" "-q" "origin"
                             reviewnator-fixture-source)
      (spy-on 'reviewnator-bitbucket--api
              :and-return-value (reviewnator-fixture-pull-request fixture))
      (let ((edited (find-file-noselect (expand-file-name "edited.txt" worktree)))
            (other (find-file-noselect (expand-file-name "other.txt" worktree)))
            (default-directory worktree))
        (reviewnator-refresh)
        (expect (buffer-live-p edited) :not :to-be-truthy)
        (expect (with-current-buffer other (buffer-string)) :to-match "ALSO IN V2"))))

  (it "refuses while a buffer of the review worktree has unsaved changes, naming it"
    (reviewnator-fixture-with-environment
      (spy-on 'reviewnator-bitbucket--api)
      (with-current-buffer (find-file-noselect (expand-file-name "other.txt" worktree))
        ;; The buffer opens read-only; the reviewer makes it writable first.
        (read-only-mode -1)
        (insert "typed")
        (let ((default-directory worktree))
          (expect (reviewnator-refresh)
                  :to-throw 'user-error
                  '("#1: other.txt has unsaved changes. Save or revert it before a refresh."))))
      (expect 'reviewnator-bitbucket--api :not :to-have-been-called)))

  (it "asks to discard local edits, and refuses naming them on no"
    (reviewnator-fixture-with-environment
      (reviewnator-fixture-agent-push fixture 'local-edit)
      (reviewnator-fixture-change-line (expand-file-name "other.txt" worktree) "other" 1 "TYPED")
      (spy-on 'reviewnator-bitbucket--api
              :and-return-value (reviewnator-fixture-pull-request fixture))
      (spy-on 'yes-or-no-p :and-return-value nil)
      (let ((default-directory worktree))
        (expect (reviewnator-refresh)
                :to-throw 'user-error
                '("#1: refresh refused: local edits in other.txt")))
      (expect (spy-calls-args-for 'yes-or-no-p 0)
              :to-equal '("#1: local edits in other.txt. Discard them and refresh? "))
      (expect 'reviewnator-bitbucket--api :not :to-have-been-called)
      (expect (reviewnator-fixture-git worktree "diff" "--name-only") :not :to-match "added")))

  (it "asks about local edits before it reads the pull request again"
    (reviewnator-fixture-with-environment
      (reviewnator-fixture-agent-push fixture 'local-edit)
      (reviewnator-fixture-change-line (expand-file-name "other.txt" worktree) "other" 1 "TYPED")
      (spy-on 'reviewnator-bitbucket--api
              :and-return-value (reviewnator-fixture-pull-request fixture))
      (let (api-calls-when-asked)
        (spy-on 'yes-or-no-p
                :and-call-fake (lambda (&rest _)
                                 (setq api-calls-when-asked
                                       (spy-calls-count 'reviewnator-bitbucket--api))
                                 t))
        (let ((default-directory worktree))
          (reviewnator-refresh))
        (expect api-calls-when-asked :to-equal 0)
        (expect 'reviewnator-bitbucket--api :to-have-been-called))))

  (it "discards local edits on yes, then refreshes"
    (reviewnator-fixture-with-environment
      (reviewnator-fixture-agent-push fixture 'local-edit)
      (reviewnator-fixture-change-line (expand-file-name "other.txt" worktree) "other" 1 "TYPED")
      (spy-on 'reviewnator-bitbucket--api
              :and-return-value (reviewnator-fixture-pull-request fixture))
      (spy-on 'yes-or-no-p :and-return-value t)
      (let ((default-directory worktree))
        (reviewnator-refresh))
      (expect 'message :to-have-been-called-with
              "%s" "#1 refreshed: 1 new commit; 3 files changed")
      (expect (reviewnator-fixture-git worktree "diff" "--" "other.txt") :not :to-match "TYPED")))

  (it "stops on a pull request from a fork, before any fetch"
    (reviewnator-fixture-with-environment
      (spy-on 'reviewnator-bitbucket--api
              :and-return-value (reviewnator-fixture-pull-request
                                 fixture :full-name "someone/repo"))
      (spy-on 'reviewnator-git-fetch)
      (let ((default-directory worktree))
        (expect (reviewnator-refresh)
                :to-throw 'user-error
                (list (concat "#1 comes from the fork someone/repo. "
                              "reviewnator reviews only branches of fixture/repo."))))
      (expect 'reviewnator-git-fetch :not :to-have-been-called)))

  (it "stops when the pull request is missing"
    (reviewnator-fixture-with-environment
      (spy-on 'reviewnator-bitbucket--api
              :and-call-fake (lambda (&rest _)
                               (signal 'reviewnator-bitbucket-error
                                       '(:kind not-found :err "404 Not Found\n" :path "/x"))))
      (let ((default-directory worktree))
        (expect (reviewnator-refresh)
                :to-throw 'user-error
                '("#1: pull request not found on Bitbucket: 404 Not Found")))))

  (it "turns a failed fetch into an error that names its kind"
    (reviewnator-fixture-with-environment
      (spy-on 'reviewnator-bitbucket--api
              :and-return-value (reviewnator-fixture-pull-request fixture :source "gone"))
      (let ((default-directory worktree))
        (expect (reviewnator-refresh)
                :to-throw 'user-error
                '("#1: source branch gone is gone from Bitbucket")))))

  (it "offers a restart that points to the log when the final check fails"
    (reviewnator-fixture-with-environment
      (reviewnator-fixture-agent-push fixture 'commit-on-top)
      (spy-on 'reviewnator-bitbucket--api
              :and-return-value (reviewnator-fixture-pull-request fixture))
      (spy-on 'reviewnator-git-refresh-check :and-return-value '("other.txt"))
      (spy-on 'yes-or-no-p :and-return-value nil)
      (let ((default-directory worktree))
        (expect (reviewnator-refresh)
                :to-throw 'user-error
                (list (concat "Refresh of #1 failed: the files differ from the new tip "
                              "(other.txt), a bug; see *reviewnator-log*"))))
      (expect (spy-calls-args-for 'yes-or-no-p 0)
              :to-equal (list (concat "Refresh of #1 failed: the files differ from the new "
                                      "tip (other.txt), a bug; see *reviewnator-log*. Restart "
                                      "the review? All hunks become unstaged; review notes "
                                      "are kept. ")))))

  (it "runs the after-refresh hook with the worktree and the result"
    (reviewnator-fixture-with-environment
      (spy-on 'reviewnator-bitbucket--api
              :and-return-value (reviewnator-fixture-pull-request fixture))
      (let* ((calls nil)
             (reviewnator-after-refresh-functions
              (list (lambda (dir result) (push (list dir (plist-get result :report)) calls))))
             (default-directory worktree))
        (reviewnator-refresh)
        (expect calls :to-equal (list (list worktree "#1 is up to date"))))))

  (it "refuses outside a review worktree"
    (let ((default-directory clone))
      (expect (reviewnator-refresh) :to-throw 'user-error '("Not in a review worktree")))))

(describe "The refresh keys"
  (it "is R in the review status buffer and g in the menu"
    (with-temp-buffer
      (reviewnator-status-mode 1)
      (expect (key-binding (kbd "R")) :to-be 'reviewnator-refresh))
    (expect (plist-get (cdr (transient-get-suffix 'reviewnator-menu "g")) :command)
            :to-be 'reviewnator-refresh)))

;;;; Merged and declined pull requests

(defun reviewnator-test--merge-and-delete (fixture)
  "Merge FIXTURE's pull request into `main' on origin and delete its branch.
Return (TIP DEST): the merged tip and `main' before the merge, the two
commits that Bitbucket keeps in a merged pull request."
  (let* ((agent (plist-get fixture :agent))
         (source (plist-get fixture :source))
         (tip (reviewnator-fixture-git agent "rev-parse" source))
         (dest (reviewnator-fixture-git agent "rev-parse" "main")))
    (reviewnator-fixture-git agent "checkout" "-q" "main")
    (reviewnator-fixture-git agent "merge" "-q" "--no-ff" "-m" "Merge the pull request" source)
    (reviewnator-fixture-git agent "push" "-q" "origin" "main")
    (reviewnator-fixture-git agent "push" "-q" "origin" "--delete" source)
    (list tip dest)))

(defun reviewnator-test--closed-pull-request (fixture state tip dest)
  "Return FIXTURE's API object in STATE, with the hashes of TIP and DEST.
Like Bitbucket, the hashes are cut to 12 characters."
  (let ((object (reviewnator-fixture-pull-request fixture :state state)))
    (setf (alist-get 'hash (alist-get 'commit (alist-get 'source object)))
          (substring tip 0 12))
    (setf (alist-get 'hash (alist-get 'commit (alist-get 'destination object)))
          (substring dest 0 12))
    object))

(defun reviewnator-test--fake-bitbucket (fixture pull-request)
  "Return a fake of `reviewnator-bitbucket--api' for FIXTURE.
It answers the pull request path with PULL-REQUEST and a commit path with
the full SHA of the commit in FIXTURE's origin."
  (lambda (path &rest _)
    (if (string-match "/commit/\\([0-9a-f]+\\)\\'" path)
        `((hash . ,(reviewnator-fixture-git (plist-get fixture :origin) "rev-parse"
                                          (concat (match-string 1 path) "^{commit}")))
          (type . "commit"))
      pull-request)))

(describe "Opening a merged or declined pull request"
  :var (fixture clone worktree)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (reviewnator-fixture-create)
          clone (file-name-as-directory (plist-get fixture :clone))
          worktree (reviewnator-git-worktree-directory clone 1))
    (spy-on 'reviewnator-magit-show))
  (after-each
    (when fixture (reviewnator-fixture-delete fixture)))

  (it "opens a merged pull request whose branch is gone, by full SHA"
    (reviewnator-fixture-with-environment
      (pcase-let* ((`(,tip ,dest) (reviewnator-test--merge-and-delete fixture))
                   (base (reviewnator-fixture-git clone "merge-base" tip dest)))
        (expect (reviewnator-fixture-git (plist-get fixture :origin) "branch" "--list"
                                       (plist-get fixture :source))
                :to-equal "")
        (spy-on 'reviewnator-bitbucket--api
                :and-call-fake (reviewnator-test--fake-bitbucket
                                fixture (reviewnator-test--closed-pull-request
                                         fixture "MERGED" tip dest)))
        (let ((reviewnator-clone-directories `(("fixture/repo" . ,clone))))
          (reviewnator-open (reviewnator-fixture-link fixture)))
        (expect 'reviewnator-bitbucket--api :to-have-been-called-with
                (concat "/repositories/fixture/repo/commit/" (substring tip 0 12)))
        (expect 'reviewnator-bitbucket--api :to-have-been-called-with
                (concat "/repositories/fixture/repo/commit/" (substring dest 0 12)))
        (expect 'reviewnator-magit-show :to-have-been-called-with worktree)
        (expect (plist-get (reviewnator-git-read-state (reviewnator-git-state-file worktree))
                           :state)
                :to-be 'merged)
        (expect (reviewnator-fixture-git clone "rev-parse" "refs/reviewnator/1/tip")
                :to-equal tip)
        (expect (reviewnator-fixture-git clone "rev-parse" "refs/reviewnator/1/base")
                :to-equal base)
        ;; The changes of the pull request as Bitbucket shows them, all unstaged.
        (expect (reviewnator-fixture-git worktree "diff" "--no-renames")
                :to-equal (reviewnator-fixture-git clone "diff" "--no-renames" base tip))
        (expect (reviewnator-fixture-git worktree "diff" "--cached" "--name-only")
                :to-equal ""))))

  (it "opens a declined pull request at its last commit, though its branch moved on"
    (reviewnator-fixture-with-environment
      (let* ((agent (plist-get fixture :agent))
             (tip (reviewnator-fixture-git agent "rev-parse" (plist-get fixture :source)))
             (dest (reviewnator-fixture-git agent "rev-parse" "main")))
        (reviewnator-fixture-agent-push fixture 'commit-on-top)
        (spy-on 'reviewnator-bitbucket--api
                :and-call-fake (reviewnator-test--fake-bitbucket
                                fixture (reviewnator-test--closed-pull-request
                                         fixture "DECLINED" tip dest)))
        (let ((reviewnator-clone-directories `(("fixture/repo" . ,clone))))
          (reviewnator-open (reviewnator-fixture-link fixture)))
        (expect (reviewnator-fixture-git clone "rev-parse" "refs/reviewnator/1/tip")
                :to-equal tip)
        (expect (plist-get (reviewnator-git-read-state (reviewnator-git-state-file worktree))
                           :state)
                :to-be 'closed)
        ;; The file stores the symbol, not Bitbucket's string.
        (expect (plist-get (with-temp-buffer
                             (insert-file-contents (reviewnator-git-state-file worktree))
                             (read (current-buffer)))
                           :state)
                :to-be 'closed))))

  (it "opens nothing when a hash cannot be expanded"
    (reviewnator-fixture-with-environment
      (pcase-let ((`(,tip ,dest) (reviewnator-test--merge-and-delete fixture)))
        (spy-on 'reviewnator-bitbucket--api
                :and-call-fake
                (lambda (path &rest _)
                  (if (string-match-p "/commit/" path)
                      (signal 'reviewnator-bitbucket-error
                              (list :kind 'not-found :err "Error: 404 Not Found\n" :path path))
                    (reviewnator-test--closed-pull-request fixture "MERGED" tip dest))))
        (spy-on 'reviewnator-git-fetch)
        (let ((reviewnator-clone-directories `(("fixture/repo" . ,clone))))
          (expect (reviewnator-open (reviewnator-fixture-link fixture))
                  :to-throw 'user-error
                  (list (format "#1: cannot expand commit %s to a full SHA: Error: 404 Not Found"
                                (substring tip 0 12)))))
        (expect 'reviewnator-git-fetch :not :to-have-been-called)
        (expect (file-exists-p worktree) :not :to-be-truthy)))))

(describe "Refreshing a review whose pull request closed"
  :var (fixture clone worktree)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (reviewnator-fixture-create)
          clone (plist-get fixture :clone))
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-fixture-open-reviewed fixture)))
    (spy-on 'message))
  (after-each
    (when fixture (reviewnator-fixture-delete fixture)))

  (it "reports a merged pull request with nothing new as merged and up to date"
    (reviewnator-fixture-with-environment
      (pcase-let ((`(,tip ,dest) (reviewnator-test--merge-and-delete fixture)))
        (spy-on 'reviewnator-bitbucket--api
                :and-call-fake (reviewnator-test--fake-bitbucket
                                fixture (reviewnator-test--closed-pull-request
                                         fixture "MERGED" tip dest)))
        (let ((default-directory worktree))
          (reviewnator-refresh))
        (expect 'message :to-have-been-called-with "%s" "#1 is merged and up to date")
        (expect (plist-get (reviewnator-git-read-state (reviewnator-git-state-file worktree))
                           :state)
                :to-be 'merged))))

  (it "reports a declined pull request with nothing new as declined and up to date"
    (reviewnator-fixture-with-environment
      (let* ((agent (plist-get fixture :agent))
             (tip (reviewnator-fixture-git agent "rev-parse" (plist-get fixture :source)))
             (dest (reviewnator-fixture-git agent "rev-parse" "main")))
        (spy-on 'reviewnator-bitbucket--api
                :and-call-fake (reviewnator-test--fake-bitbucket
                                fixture (reviewnator-test--closed-pull-request
                                         fixture "DECLINED" tip dest)))
        (let ((default-directory worktree))
          (reviewnator-refresh))
        (expect 'message :to-have-been-called-with "%s" "#1 is declined and up to date"))))

  (it "moves to the final version of a pull request merged since the last refresh"
    (reviewnator-fixture-with-environment
      (reviewnator-fixture-agent-push fixture 'commit-on-top)
      (pcase-let ((`(,tip ,dest) (reviewnator-test--merge-and-delete fixture)))
        (spy-on 'reviewnator-bitbucket--api
                :and-call-fake (reviewnator-test--fake-bitbucket
                                fixture (reviewnator-test--closed-pull-request
                                         fixture "MERGED" tip dest)))
        (let ((default-directory worktree))
          (reviewnator-refresh))
        (expect 'message :to-have-been-called-with
                "%s" "#1 refreshed: 1 new commit; 3 files changed")
        (expect (reviewnator-fixture-git clone "rev-parse" "refs/reviewnator/1/tip")
                :to-equal tip)
        (expect (plist-get (reviewnator-git-read-state (reviewnator-git-state-file worktree))
                           :state)
                :to-be 'merged)
        (expect (reviewnator-fixture-git worktree "diff" "--name-only")
                :to-match "added-later.txt")))))

;;;; Undo, interrupted refresh and restart

(require 'reviewnator-status-fixture
         (expand-file-name "reviewnator-status-fixture"
                           (file-name-directory (or load-file-name buffer-file-name))))

(defconst reviewnator-test--reviewed
  '("deleted.txt" "edited.txt" "new-file.txt" "renamed-new.txt" "renamed-old.txt")
  "The reviewed files of the fixture review.")

(defun reviewnator-test--staged (worktree)
  "Return the names of the reviewed files of WORKTREE."
  (split-string (reviewnator-fixture-git worktree "diff" "--cached" "--no-renames"
                                       "--name-only")
                "\n" t))

(defun reviewnator-test--interrupt (fixture worktree)
  "Refresh WORKTREE of FIXTURE with the git steps and stop after the file step."
  (let ((hook (expand-file-name ".git/hooks/post-checkout" (plist-get fixture :clone))))
    (make-directory (file-name-directory hook) t)
    (with-temp-file hook (insert "#!/bin/sh\nexit 1\n"))
    (set-file-modes hook #o755)
    (condition-case nil
        (reviewnator-git-refresh worktree (list :source (plist-get fixture :source)
                                              :destination (plist-get fixture :destination)
                                              :state 'open))
      (reviewnator-git-error nil))
    (delete-file hook)))

(defun reviewnator-test--marker (worktree)
  "Return the `:refresh-in-progress' of the review of WORKTREE."
  (plist-get (reviewnator-git-read-state (reviewnator-git-state-file worktree))
             :refresh-in-progress))

(describe "reviewnator-undo-refresh"
  :var (fixture worktree)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (reviewnator-fixture-create))
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-fixture-open-reviewed fixture))
      (reviewnator-fixture-agent-push fixture 'commit-on-top))
    (spy-on 'reviewnator-bitbucket--api
            :and-return-value (reviewnator-fixture-pull-request fixture))
    (spy-on 'message))
  (after-each
    (reviewnator-status-fixture-kill-buffers)
    (when fixture (reviewnator-fixture-delete fixture)))

  (it "asks, then puts the review back to before the last refresh"
    (reviewnator-fixture-with-environment
      (let ((default-directory worktree))
        (reviewnator-refresh)
        (spy-on 'yes-or-no-p :and-return-value t)
        (reviewnator-undo-refresh))
      (expect (spy-calls-args-for 'yes-or-no-p 0)
              :to-equal '("#1: undo the last refresh? "))
      (expect 'message :to-have-been-called-with "#%s: the last refresh is undone" 1)
      (expect (reviewnator-test--staged worktree) :to-equal reviewnator-test--reviewed)
      (expect (file-exists-p (expand-file-name "added-later.txt" worktree))
              :not :to-be-truthy)))

  (it "changes nothing on no"
    (reviewnator-fixture-with-environment
      (let ((default-directory worktree))
        (reviewnator-refresh)
        (spy-on 'yes-or-no-p :and-return-value nil)
        (reviewnator-undo-refresh))
      (expect (file-exists-p (expand-file-name "added-later.txt" worktree)) :to-be-truthy)))

  (it "refuses unsaved buffers and local edits, naming them"
    (reviewnator-fixture-with-environment
      (spy-on 'yes-or-no-p :and-return-value t)
      (let ((default-directory worktree))
        (reviewnator-refresh)
        (reviewnator-fixture-change-line (expand-file-name "other.txt" worktree)
                                       "other" 1 "TYPED")
        (expect (reviewnator-undo-refresh)
                :to-throw 'user-error '("#1: undo refused: local edits in other.txt"))
        (with-current-buffer (find-file-noselect (expand-file-name "edited.txt" worktree))
          ;; The buffer opens read-only; the reviewer makes it writable first.
          (read-only-mode -1)
          (insert "typed")
          (expect (reviewnator-undo-refresh)
                  :to-throw 'user-error
                  '("#1: edited.txt has unsaved changes. Save or revert it before an undo."))
          (set-buffer-modified-p nil)))))

  (it "refuses when there is no refresh to undo, before asking"
    (reviewnator-fixture-with-environment
      (spy-on 'yes-or-no-p)
      (let ((default-directory worktree))
        (expect (reviewnator-undo-refresh)
                :to-throw 'user-error '("#1: there is no refresh to undo")))
      (expect 'yes-or-no-p :not :to-have-been-called)))

  (it "is u in the menu"
    (expect (plist-get (cdr (transient-get-suffix 'reviewnator-menu "u")) :command)
            :to-be 'reviewnator-undo-refresh)))

(describe "An interrupted refresh"
  :var (fixture worktree prompts)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (reviewnator-fixture-create)
          prompts nil)
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-fixture-open-reviewed fixture))
      (reviewnator-fixture-agent-push fixture 'commit-on-top)
      (reviewnator-test--interrupt fixture worktree))
    (spy-on 'reviewnator-bitbucket--api
            :and-return-value (reviewnator-fixture-pull-request fixture))
    (spy-on 'message))
  (after-each
    (reviewnator-status-fixture-kill-buffers)
    (when fixture (reviewnator-fixture-delete fixture)))

  (it "is completed by default when a C-c r command runs"
    (reviewnator-fixture-with-environment
      (spy-on 'completing-read
              :and-call-fake (lambda (prompt collection _p _r _i _h default &rest _)
                               (push (list prompt collection) prompts)
                               default))
      (expect (reviewnator-test--marker worktree) :to-be-truthy)
      (let ((default-directory worktree))
        (reviewnator-refresh))
      (expect prompts
              :to-equal '(("The last refresh of #1 was interrupted. Complete it or undo it \
(default Complete it): "
                           ("Complete it" "Undo it"))))
      (expect 'message :to-have-been-called-with
              "%s" "#1 refreshed: 1 new commit; 3 files changed")
      (expect 'message :to-have-been-called-with "%s" "#1 is up to date")
      (expect (reviewnator-test--marker worktree) :not :to-be-truthy)
      (expect (reviewnator-test--staged worktree) :to-equal reviewnator-test--reviewed)
      (expect (reviewnator-fixture-git worktree "diff" "--name-only")
              :to-match "added-later.txt")))

  (it "is undone on request, as the undo command does"
    (reviewnator-fixture-with-environment
      (spy-on 'completing-read :and-return-value "Undo it")
      (spy-on 'yes-or-no-p)
      (let ((default-directory worktree))
        (reviewnator-undo-refresh))
      (expect 'yes-or-no-p :not :to-have-been-called)
      (expect 'message :to-have-been-called-with "#%s: the interrupted refresh is undone" 1)
      (expect (reviewnator-test--marker worktree) :not :to-be-truthy)
      (expect (reviewnator-test--staged worktree) :to-equal reviewnator-test--reviewed)
      (expect (file-exists-p (expand-file-name "added-later.txt" worktree))
              :not :to-be-truthy)
      (expect (reviewnator-fixture-git (plist-get fixture :clone) "for-each-ref"
                                     "refs/reviewnator/1/reviewed" "refs/reviewnator/1/new-*")
              :to-equal "")))

  (it "is offered when the review status buffer is created"
    (reviewnator-fixture-with-environment
      (spy-on 'completing-read :and-return-value "Complete it")
      (reviewnator-status-fixture-show worktree)
      (expect 'completing-read :to-have-been-called)
      (expect (reviewnator-test--marker worktree) :not :to-be-truthy)
      (expect (reviewnator-status-fixture-files 'unstaged) :to-contain "added-later.txt"))))

(describe "The restart offered by reviewnator-refresh"
  :var (fixture clone worktree)
  (before-each
    (assume (reviewnator-fixture-git-ok-p) "git is older than 2.43")
    (setq fixture (reviewnator-fixture-create)
          clone (plist-get fixture :clone))
    (reviewnator-fixture-with-environment
      (setq worktree (reviewnator-fixture-open-reviewed fixture))
      (reviewnator-fixture-agent-push fixture 'rebase-clean))
    (spy-on 'reviewnator-bitbucket--api
            :and-return-value (reviewnator-fixture-pull-request fixture))
    (spy-on 'message))
  (after-each
    (reviewnator-status-fixture-kill-buffers)
    (when fixture (reviewnator-fixture-delete fixture)))

  (it "restarts on yes when the tree merge fails, keeping the notes"
    (reviewnator-fixture-with-environment
      (spy-on 'reviewnator-git-carry-reviewed
              :and-call-fake (lambda (&rest _)
                               (signal 'reviewnator-git-error
                                       '(:args ("merge-tree") :exit 128 :err "bad\n"))))
      (spy-on 'yes-or-no-p :and-return-value t)
      (let* ((git-dir (reviewnator-git-dir worktree))
             (note (reviewnator-notes-add git-dir '(:file "other.txt" :instruction "Why?")))
             (default-directory worktree))
        (reviewnator-refresh)
        (expect (reviewnator-notes-get git-dir 1) :to-equal note))
      (expect (spy-calls-args-for 'yes-or-no-p 0)
              :to-equal (list (concat "Refresh of #1 failed: the tree merge failed: bad. "
                                      "Restart the review? All hunks become unstaged; "
                                      "review notes are kept. ")))
      (expect 'message :to-have-been-called-with
              "%s" "#1 restarted: all hunks are unstaged; review notes are kept")
      (expect (reviewnator-test--staged worktree) :to-equal nil)
      (expect (reviewnator-fixture-git worktree "rev-parse" "HEAD")
              :to-equal (reviewnator-fixture-git (plist-get fixture :agent) "rev-parse" "main"))))

  (it "ends with the error and changes nothing on no"
    (reviewnator-fixture-with-environment
      (spy-on 'reviewnator-git-carry-reviewed
              :and-call-fake (lambda (&rest _)
                               (signal 'reviewnator-git-error
                                       '(:args ("merge-tree") :exit 128 :err "bad\n"))))
      (spy-on 'yes-or-no-p :and-return-value nil)
      (let ((default-directory worktree))
        (expect (reviewnator-refresh)
                :to-throw 'user-error '("Refresh of #1 failed: the tree merge failed: bad")))
      (expect (reviewnator-test--staged worktree) :to-equal reviewnator-test--reviewed)))

  (it "is offered when the refs of the review are gone"
    (reviewnator-fixture-with-environment
      (dolist (name '("tip" "base" "dest"))
        (reviewnator-fixture-git clone "update-ref" "-d" (concat "refs/reviewnator/1/" name)))
      (spy-on 'yes-or-no-p :and-return-value t)
      (let ((default-directory worktree))
        (reviewnator-refresh))
      (expect (car (spy-calls-args-for 'yes-or-no-p 0))
              :to-match "\\`Refresh of #1 failed: the refs of the review are gone \
(tip, base, dest)\\. Restart the review\\?")
      (expect (reviewnator-test--staged worktree) :to-equal nil)
      (expect (reviewnator-git-missing-refs worktree) :to-equal nil))))

(provide 'reviewnator-test)
;;; reviewnator-test.el ends here
