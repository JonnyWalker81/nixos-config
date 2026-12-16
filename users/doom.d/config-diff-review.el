;;; config-diff-review.el --- Pull-request-style diff review -*- lexical-binding: t; -*-

;; ============================================================================
;; DIFF-REVIEW CONFIGURATION
;; ============================================================================
;; https://github.com/xiaoxinghu/diff-review
;;
;; Review a branch (or a worktree's uncommitted changes) the way a pull request
;; page does: a file tree, the real files with removed lines inline, viewed
;; marks and comment threads. A review is a JSON file under .git/review/, so
;; an agent can read and write the same review.

(use-package! diff-review
  :defer t
  :init
  ;; Prefix for the commands in a file under review. The default "C-c _" needs
  ;; shift; "C-c r" is unbound here. `C-c r C-h' lists the commands.
  (setq diff-review-command-prefix "C-c r")

  ;; Adds the "Worktree branches" section to magit-status and `d v' (Review) to
  ;; the magit-diff transient. Waiting for magit keeps the package out of
  ;; startup: the mode's autoload loads it.
  (after! magit (diff-review-magit-mode)))

;; ----------------------------------------------------------------------------
;; Reviewing a GitHub pull request
;; ----------------------------------------------------------------------------
;; diff-review only knows local refs, so `jr/diff-review-pull-request' fetches
;; the pull request and opens a review of it. Nothing is posted to GitHub.

(defun jr/diff-review--gh-json (&rest args)
  "Run gh with ARGS in `default-directory' and return its JSON output.
Objects are alists and arrays are lists."
  (let ((err (make-temp-file "gh-stderr")))
    (unwind-protect
        (with-temp-buffer
          (if (zerop (apply #'process-file "gh" nil (list t err) nil args))
              (progn (goto-char (point-min))
                     (json-parse-buffer :object-type 'alist :array-type 'list))
            (user-error "gh %s: %s" (car args)
                        (with-temp-buffer
                          (insert-file-contents err)
                          (string-trim (buffer-string))))))
      (delete-file err))))

(defun jr/diff-review--pr-remote (url)
  "The git remote hosting the pull request at URL, else \"origin\".
In a fork the pull request usually lives on another remote, upstream say."
  (or (and (string-match "github\\.com/\\([^/]+/[^/]+\\)/pull/" url)
           (let ((case-fold-search t)
                 (repo (concat "[/:]" (regexp-quote (match-string 1 url))
                               "\\(?:\\.git\\)?/?\\'")))
             (seq-find (lambda (remote)
                         (string-match-p repo (or (magit-get "remote" remote "url") "")))
                       (magit-list-remotes))))
      "origin"))

(defun jr/diff-review--read-pr ()
  "Read a pull request number: the one at point in a forge buffer, else ask.
The prompt lists the open pull requests and takes any number typed."
  (or (and (fboundp 'forge-pullreq-at-point)
           (when-let* ((pr (ignore-errors (forge-pullreq-at-point))))
             (oref pr number)))
      (let* ((prs (jr/diff-review--gh-json "pr" "list" "--limit" "100"
                                           "--json" "number,title,author"))
             (candidates (mapcar (lambda (pr)
                                   (let-alist pr
                                     (format "#%d %s (%s)" .number .title .author.login)))
                                 prs))
             (choice (completing-read
                      "Review pull request (pick, or type a number): "
                      (lambda (string pred action)
                        (if (eq action 'metadata)
                            '(metadata (display-sort-function . identity))
                          (complete-with-action action candidates string pred))))))
        (if (string-match "\\`#?\\([0-9]+\\)" choice)
            (string-to-number (match-string 1 choice))
          (user-error "Not a pull request number: %s" choice)))))

(defun jr/diff-review-pull-request (number)
  "Fetch GitHub pull request NUMBER and review it against its base branch.
Interactively, review the pull request at point in a forge buffer, else
pick an open one or type any number.

The head is fetched to refs/pull/NUMBER/head, which is not a branch, so
nothing is checked out and no local branch is made.  The base is fetched
too and the review is against the remote's copy of it, not a local branch
that may be behind.  Run it again after the author pushes, then `gr' in
the overview: the review file is kept, so the viewed marks and comments
are too."
  (interactive (list (jr/diff-review--read-pr)))
  (require 'magit)
  (let* ((default-directory (or (magit-toplevel)
                                (user-error "Not in a git repository")))
         (pr (jr/diff-review--gh-json "pr" "view" (number-to-string number)
                                      "--json" "baseRefName,url"))
         (base (alist-get 'baseRefName pr))
         (remote (jr/diff-review--pr-remote (alist-get 'url pr)))
         (head (format "pull/%d/head" number)))
    (message "Fetching pull request #%d from %s..." number remote)
    (unless (zerop (magit-call-git "fetch" remote (concat "refs/heads/" base)
                                   (format "+refs/pull/%d/head:refs/%s" number head)))
      (user-error "Could not fetch pull request #%d from %s; see `magit-process'"
                  number remote))
    (diff-review-find-file
     (expand-file-name (format "review/pr-%d.json" number)
                       (expand-file-name (magit-git-string "rev-parse" "--git-common-dir")))
     ;; The main worktree as the root, as `diff-review-branch' does: the
     ;; review outlives the worktree it was started from.
     (or (car (car (magit-list-worktrees))) default-directory)
     (concat remote "/" base)
     head)))

;; ----------------------------------------------------------------------------
;; Reviewing uncommitted changes
;; ----------------------------------------------------------------------------
;; Neovim's <leader>gvv (a bare :DiffviewOpen): what the worktree has not
;; committed.  A review against the base "HEAD" is that, since the merge-base
;; of HEAD with itself is HEAD; the file keeps the name, not the hash, so
;; after a commit `gr' shows what is left.  Each worktree has its own file,
;; under its own git directory.

(defcustom jr/diff-review-uncommitted-untracked t
  "Non-nil to show new files in `jr/diff-review-uncommitted'.
git diff lists no untracked file, so they are added with `git add -N'
(intent to add): the index then knows the path but none of its content,
and nothing else about the worktree changes.  `git reset PATH' undoes it."
  :type 'boolean
  :group 'diff-review)

(defun jr/diff-review-uncommitted ()
  "Review this worktree's uncommitted changes, staged or not, against HEAD."
  (interactive)
  (require 'magit)
  (require 'diff-review)
  (let* ((default-directory (or (magit-toplevel) (user-error "Not in a git repository")))
         (file (expand-file-name "review/uncommitted.json"
                                 (magit-git-string "rev-parse" "--absolute-git-dir")))
         (open (find-buffer-visiting file)))
    (when-let* ((new (and jr/diff-review-uncommitted-untracked (magit-untracked-files))))
      (magit-call-git "add" "-N" "--" new))
    (diff-review-find-file file default-directory "HEAD")
    ;; Already open: rescan, or it shows the changes as they were.
    (when open (diff-review-refresh))))

;; Entry points under `SPC g v'. Direct SPC-sequences, not a `:prefix' cons,
;; which would recreate the `SPC g' keymap (see config-git-utils.el).
(map! :leader
      :desc "Review uncommitted"  "g v v" #'jr/diff-review-uncommitted
      :desc "Review pull request" "g v p" #'jr/diff-review-pull-request
      :desc "Review branch"       "g v b" #'diff-review-branch
      :desc "Open review file"    "g v f" #'diff-review-find-file)
(after! which-key
  (which-key-add-key-based-replacements "SPC g v" "review"))

;; Vim keys in a file under review. The package binds its own evil keys in the
;; overview and the sidebar (gj/gk files, gr rescan, v viewed, u next unviewed,
;; A approve, C request changes, q quit) but only the prefix in files.
;; `]c'/`[c' shadow Doom's next/previous-comment while a review is on; the
;; rest are unbound otherwise. The package's README suggests `gc' for comment,
;; which is evil-nerd-commenter's operator here, hence `gC'.
(after! evil
  (evil-define-minor-mode-key 'normal 'diff-review-file-mode
    "]c" #'diff-review-next-hunk
    "[c" #'diff-review-previous-hunk
    "zv" #'diff-review-viewed-and-next
    "zf" #'diff-review-toggle-focus
    "zd" #'diff-review-toggle-inline-removed)
  (evil-define-minor-mode-key '(normal visual) 'diff-review-file-mode
    "gC" #'diff-review-comment))

(provide 'config-diff-review)
;;; config-diff-review.el ends here
