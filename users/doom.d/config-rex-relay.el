;;; config-rex-relay.el --- Send code and review comments to a Rex agent -*- lexical-binding: t; -*-

;; The Emacs side of rex-relay.nvim (github.com/crierr/rex-relay.nvim), with
;; its keys under SPC r: `file:line' references, and review comments that
;; collect on lines until they are sent, go to a CLI agent (Claude Code, Pi,
;; OpenCode, ...) in another pane of the same Rex session, through the `rex'
;; CLI.  Rex says which panes run an agent (program_status), so nothing
;; guesses from process names.
;;
;; The agent is the only one in this Rex tab, else the only one in the
;; session, else you pick.  Comments live in overlays, so they follow edits,
;; until they are sent; killing a buffer drops its comments.
;;
;; In a diff-review file (SPC g v v and friends) the file is the real one, so
;; these work there too.  Removed lines are only overlays: comment on the
;; line beside one.  A branch review may show a commit no worktree has from
;; a throwaway worktree under .git/review/worktrees/HASH; its comments name
;; the file in the main worktree, "(at HASH)".

(require 'cl-lib)
(require 'json)
(require 'seq)
(require 'subr-x)

(declare-function dired-get-marked-files "dired")
(declare-function evil-exit-visual-state "evil-states")

(defgroup jr/rex-relay nil
  "Send code references and review comments to an agent in Rex."
  :group 'tools)

(defface jr/rex-relay-comment '((t :inherit font-lock-doc-face :slant italic))
  "Face of a pending comment shown under its lines."
  :group 'jr/rex-relay)

;;;; Talking to Rex

(defun jr/rex-relay--environment ()
  "`process-environment' with the selected frame's REX_ variables.
Under emrex every pane is an emacsclient frame of one daemon, so the pane's
REX_BLOCK is the frame's, not the daemon's."
  (append (seq-filter (lambda (var) (string-prefix-p "REX_" var))
                      (frame-parameter nil 'environment))
          process-environment))

(defun jr/rex-relay--run (input &rest args)
  "Run rex with ARGS, INPUT on stdin when non-nil, and return its parsed JSON.
Signal a `user-error' with rex's message when it fails."
  (let ((process-environment (jr/rex-relay--environment))
        (default-directory (if (file-remote-p default-directory)
                               (expand-file-name "~/")
                             default-directory))
        (errors (make-temp-file "rex-relay")))
    (unwind-protect
        (with-temp-buffer
          (when input (insert input))
          (let ((status (apply #'call-process-region (point-min) (point-max)
                               "rex" t (list t errors) nil args)))
            (unless (eql status 0)
              (user-error "rex-relay: rex %s: %s" (car args)
                          (with-temp-buffer
                            (insert-file-contents errors)
                            (string-trim (buffer-string)))))
            (goto-char (point-min))
            (and (re-search-forward "[[{]" nil t)
                 (progn (backward-char)
                        (json-parse-buffer :object-type 'alist :array-type 'list
                                           :null-object nil :false-object nil)))))
      (delete-file errors))))

(defun jr/rex-relay--blocks (block)
  "The blocks of the session holding BLOCK, or nil if BLOCK is gone."
  (ignore-errors
    (alist-get 'blocks (jr/rex-relay--run nil "block" "ls" "-s" block "--json"))))

(defun jr/rex-relay--home ()
  "This Emacs's Rex pane and its session's blocks, as (BLOCK . BLOCKS).
The selected frame's REX_BLOCK, else one of another frame's (a pane closed
under emrex leaves its frames' variables pointing at nothing)."
  (let ((candidates
         (delete-dups
          (delq nil (cons (getenv "REX_BLOCK" (selected-frame))
                          (append (mapcar (lambda (f) (getenv "REX_BLOCK" f)) (frame-list))
                                  (list (getenv "REX_BLOCK"))))))))
    (unless (seq-some (lambda (b) (not (string-empty-p b))) candidates)
      (user-error "rex-relay: not inside a Rex terminal (REX_BLOCK unset)"))
    (or (seq-some (lambda (block)
                    (let ((blocks (jr/rex-relay--blocks block)))
                      (and (seq-find (lambda (b) (equal (alist-get 'block_id b) block)) blocks)
                           (cons block blocks))))
                  (seq-remove #'string-empty-p candidates))
        (user-error "rex-relay: this Emacs's Rex pane is gone"))))

(defun jr/rex-relay--call (home block method &optional args)
  "Call METHOD on Rex BLOCK, from the session of HOME, with JSON ARGS."
  (apply #'jr/rex-relay--run (and args (json-serialize args))
         "block" "call" "-s" home "-b" block method (and args '("-"))))

(defun jr/rex-relay--agents ()
  "The agents in this Rex session, those in this tab first.
Each is a plist: :home, :block, :app, :state, :cwd, :same-tab."
  (pcase-let* ((`(,home . ,blocks) (jr/rex-relay--home))
               (tab (alist-get 'window_id
                               (seq-find (lambda (b) (equal (alist-get 'block_id b) home))
                                         blocks)))
               (agents nil))
    (dolist (b blocks)
      (let ((id (alist-get 'block_id b)))
        (unless (equal id home)
          (when-let* ((status (ignore-errors (jr/rex-relay--call home id "program_status")))
                      (record (car (alist-get 'records status)))
                      (app (alist-get 'app record)))
            (let ((process (ignore-errors (jr/rex-relay--call home id "process"))))
              (push (list :home home :block id
                          :app (or (alist-get 'effective_app record) app)
                          :state (or (alist-get 'state record) "?")
                          :cwd (or (alist-get 'cwd (alist-get 'foreground process)) "")
                          :same-tab (and tab (equal (alist-get 'window_id b) tab)))
                    agents))))))
    (sort (nreverse agents)
          (lambda (a b) (and (plist-get a :same-tab) (not (plist-get b :same-tab)))))))

(defun jr/rex-relay--agent ()
  "The agent to send to: the lone one in this tab, else in the session, else ask."
  (let* ((agents (or (jr/rex-relay--agents)
                     (user-error "rex-relay: no agents in this Rex session")))
         (in-tab (seq-filter (lambda (a) (plist-get a :same-tab)) agents)))
    (cond
     ((= (length in-tab) 1) (car in-tab))
     ((= (length agents) 1) (car agents))
     (t (let* ((choices
                (mapcar (lambda (a)
                          (cons (format "%s · %s · %s%s"
                                        (plist-get a :app) (plist-get a :state)
                                        (file-name-nondirectory
                                         (directory-file-name (plist-get a :cwd)))
                                        (if (plist-get a :same-tab) " (this tab)" ""))
                                a))
                        agents)))
          (cdr (assoc (completing-read "Send to agent: " choices nil t) choices)))))))

(defun jr/rex-relay--write (agent text &optional submit)
  "Type TEXT into AGENT's input like a paste; press Enter after a beat if SUBMIT.
The beat lets the agent's TUI finish taking the paste, as rex-relay.nvim does."
  (let ((home (plist-get agent :home))
        (block (plist-get agent :block)))
    (when (seq-find (lambda (m) (and (eql (alist-get 'number m) 2004) (alist-get 'set m)))
                    (alist-get 'modes (ignore-errors (jr/rex-relay--call home block "modes"))))
      (setq text (concat "\e[200~" text "\e[201~")))
    (jr/rex-relay--call home block "write" `((data . ,text)))
    (when submit
      (let ((env (jr/rex-relay--environment)))
        (run-at-time 0.3 nil
                     (lambda ()
                       (let ((process-environment env))
                         (condition-case err
                             (jr/rex-relay--call home block "write" '((data . "\r")))
                           (error (message "rex-relay: submit failed: %s"
                                           (error-message-string err)))))))))))

(defun jr/rex-relay--focus (agent)
  "Move Rex's focus to AGENT's pane."
  (jr/rex-relay--run nil "block" "focus" "-s" (plist-get agent :home) (plist-get agent :block)))

;;;; Locations

(defun jr/rex-relay--real-file (file)
  "FILE as the agent should see it, and the commit it is at, as (PATH . REV).
A diff-review throwaway worktree, .git/review/worktrees/HASH/PATH, stands for
PATH in the main worktree at HASH.  REV is nil for any other file."
  (let ((file (file-truename file)))
    (if (string-match "\\`\\(.*?\\)/\\.git/review/worktrees/\\([0-9a-f]+\\)/\\(.*\\)\\'" file)
        (cons (concat (match-string 1 file) "/" (match-string 3 file))
              (substring (match-string 2 file) 0 (min 11 (length (match-string 2 file)))))
      (cons file nil))))

(defun jr/rex-relay--location (file &optional start end cwd)
  "FILE as `path', `path:START' or `path:START-END'.
Relative to CWD when FILE is inside it."
  (pcase-let* ((`(,path . ,rev) (jr/rex-relay--real-file file))
               (prefix (and cwd (not (string-empty-p cwd))
                            (file-name-as-directory (file-truename cwd)))))
    (when (and prefix (string-prefix-p prefix path))
      (setq path (substring path (length prefix))))
    (concat path
            (cond ((null start) "")
                  ((eql start end) (format ":%d" start))
                  (t (format ":%d-%d" start end)))
            (if rev (format " (at %s)" rev) ""))))

(defun jr/rex-relay--lines ()
  "The lines under point or the region, as (START . END)."
  (if (use-region-p)
      (let* ((beg (region-beginning))
             (end (region-end))
             ;; A line-wise region ends at the start of the next line.
             (end (if (and (> end beg) (save-excursion (goto-char end) (bolp))) (1- end) end)))
        (cons (line-number-at-pos beg) (line-number-at-pos end)))
    (let ((line (line-number-at-pos)))
      (cons line line))))

(defun jr/rex-relay--done-with-region ()
  "Leave the region or visual state the command was given."
  (if (and (bound-and-true-p evil-local-mode) (fboundp 'evil-visual-state-p)
           (evil-visual-state-p))
      (evil-exit-visual-state)
    (deactivate-mark)))

(defun jr/rex-relay--targets ()
  "What to point the agent at: (FILES START END).
In dired, the marked files (or the one at point) without lines; elsewhere the
buffer's file with the lines under point or the region."
  (cond
   ((derived-mode-p 'dired-mode)
    (list (or (dired-get-marked-files) (user-error "rex-relay: no file here")) nil nil))
   ((buffer-file-name)
    (pcase-let ((`(,start . ,end) (jr/rex-relay--lines)))
      (list (list (buffer-file-name)) start end)))
   (t (user-error "rex-relay: buffer has no file"))))

;;;; References

(defun jr/rex-relay-ref (&optional focus)
  "Type `path:line ' for point or the region at the agent's prompt; never submit.
In dired, the marked files' paths.  With FOCUS, or a prefix argument, move
Rex's focus to the agent too, to keep typing there."
  (interactive "P")
  (pcase-let ((`(,files ,start ,end) (jr/rex-relay--targets))
              (agent (jr/rex-relay--agent)))
    (jr/rex-relay--done-with-region)
    (jr/rex-relay--write
     agent
     (concat (mapconcat (lambda (f) (jr/rex-relay--location f start end (plist-get agent :cwd)))
                        files " ")
             " "))
    (when focus (jr/rex-relay--focus agent))))

(defun jr/rex-relay-ref-focus ()
  "Type `path:line ' at the agent's prompt, then focus the agent's pane."
  (interactive)
  (jr/rex-relay-ref t))

(defun jr/rex-relay-yank ()
  "Copy `/abs/path:line' for point or the region; needs no Rex or agent."
  (interactive)
  (pcase-let* ((`(,files ,start ,end) (jr/rex-relay--targets))
               (text (mapconcat (lambda (f) (jr/rex-relay--location f start end)) files " ")))
    (jr/rex-relay--done-with-region)
    (kill-new text)
    (message "rex-relay: copied %s" text)))

;;;; Comments

(defvar jr/rex-relay--overlays nil
  "The overlays of the pending comments, in no order.")

(defun jr/rex-relay--live ()
  "The pending comments' overlays, dropping those whose buffer is gone."
  (setq jr/rex-relay--overlays (seq-filter #'overlay-buffer jr/rex-relay--overlays)))

(defun jr/rex-relay--show (ov text)
  "Set comment overlay OV's TEXT and show it under its last line."
  (overlay-put ov 'jr/rex-relay text)
  (overlay-put ov 'after-string
               (concat "\n" (propertize (concat "  💬 " text) 'face 'jr/rex-relay-comment))))

(defun jr/rex-relay--entry (ov)
  "Comment overlay OV as a plist: :overlay :text :file :start :end."
  (with-current-buffer (overlay-buffer ov)
    (list :overlay ov :text (overlay-get ov 'jr/rex-relay)
          :file (buffer-file-name)
          :start (line-number-at-pos (overlay-start ov))
          :end (line-number-at-pos (overlay-end ov)))))

(defun jr/rex-relay--entries ()
  "The pending comments, by file then line."
  (sort (mapcar #'jr/rex-relay--entry (jr/rex-relay--live))
        (lambda (a b)
          (let ((fa (plist-get a :file)) (fb (plist-get b :file)))
            (if (equal fa fb) (< (plist-get a :start) (plist-get b :start)) (string< fa fb))))))

(defun jr/rex-relay-comment (text)
  "Comment TEXT on the line under point or the lines of the region.
Comments wait until `jr/rex-relay-send' or `jr/rex-relay-submit'."
  (interactive
   (progn (unless (buffer-file-name) (user-error "rex-relay: buffer has no file"))
          (list (read-string "Comment: "))))
  (when (string-empty-p (string-trim text)) (user-error "rex-relay: empty comment"))
  (pcase-let* ((`(,start . ,end) (jr/rex-relay--lines))
               (ov (save-excursion
                     (make-overlay (progn (goto-char (point-min)) (forward-line (1- start)) (point))
                                   (progn (goto-char (point-min)) (forward-line (1- end))
                                          (line-end-position))
                                   ;; Text typed at the first line's start goes
                                   ;; before the comment, not into it.
                                   nil t nil))))
    (jr/rex-relay--done-with-region)
    (overlay-put ov 'evaporate nil)
    (jr/rex-relay--show ov text)
    (push ov jr/rex-relay--overlays)
    (jr/rex-relay--list-refresh)
    (message "rex-relay: %d comment(s) pending" (length (jr/rex-relay--live)))))

(defun jr/rex-relay--at-point ()
  "The comment overlay for point, in a file or the comment list; ask if several."
  (let ((found (if (derived-mode-p 'jr/rex-relay-list-mode)
                   (and (tabulated-list-get-id) (list (tabulated-list-get-id)))
                 (let ((line (line-number-at-pos)))
                   (seq-filter (lambda (ov)
                                 (and (eq (overlay-buffer ov) (current-buffer))
                                      (<= (line-number-at-pos (overlay-start ov)) line
                                          (line-number-at-pos (overlay-end ov)))))
                               (jr/rex-relay--live))))))
    (cond ((null found) (user-error "rex-relay: no comment here"))
          ((null (cdr found)) (car found))
          (t (let ((choices (mapcar (lambda (ov) (cons (overlay-get ov 'jr/rex-relay) ov)) found)))
               (cdr (assoc (completing-read "Which comment: " choices nil t) choices)))))))

(defun jr/rex-relay-edit ()
  "Edit the comment under point."
  (interactive)
  (let* ((ov (jr/rex-relay--at-point))
         (text (read-string "Comment: " (overlay-get ov 'jr/rex-relay))))
    (unless (string-empty-p (string-trim text))
      (jr/rex-relay--show ov text)
      (jr/rex-relay--list-refresh))))

(defun jr/rex-relay-delete ()
  "Delete the comment under point."
  (interactive)
  (let ((ov (jr/rex-relay--at-point)))
    (delete-overlay ov)
    (jr/rex-relay--live)
    (jr/rex-relay--list-refresh)))

(defun jr/rex-relay-clear ()
  "Delete every pending comment."
  (interactive)
  (mapc #'delete-overlay (jr/rex-relay--live))
  (setq jr/rex-relay--overlays nil)
  (jr/rex-relay--list-refresh))

(defun jr/rex-relay--format (entries cwd)
  "The message for ENTRIES, paths relative to the agent's CWD.
The same message rex-relay.nvim sends, so the agent sees one format."
  (let ((i 0))
    (concat
     "Code review comments from my editor:\n\n"
     (mapconcat
      (lambda (e)
        (let ((ov (plist-get e :overlay)))
          (concat
           (format "%d. %s\n" (cl-incf i)
                   (jr/rex-relay--location (plist-get e :file) (plist-get e :start)
                                           (plist-get e :end) cwd))
           (with-current-buffer (overlay-buffer ov)
             (save-excursion
               (goto-char (overlay-start ov))
               (let (quoted)
                 (dotimes (_ (min 3 (1+ (- (plist-get e :end) (plist-get e :start)))))
                   (push (concat "   > " (buffer-substring-no-properties
                                          (line-beginning-position) (line-end-position)))
                         quoted)
                   (forward-line 1))
                 (mapconcat #'identity (nreverse quoted) "\n"))))
           "\n   Comment: " (plist-get e :text) "\n")))
      entries "\n")
     "\nPlease address each comment.")))

(defun jr/rex-relay-send (&optional submit)
  "Paste every pending comment into the agent's input, then drop them.
With SUBMIT, or a prefix argument, press Enter too."
  (interactive "P")
  (let ((entries (or (jr/rex-relay--entries) (user-error "rex-relay: no comments to send")))
        (agent (jr/rex-relay--agent)))
    (jr/rex-relay--write agent (jr/rex-relay--format entries (plist-get agent :cwd)) submit)
    (jr/rex-relay-clear)
    (message "rex-relay: sent %d comment(s) to %s" (length entries) (plist-get agent :app))))

(defun jr/rex-relay-submit ()
  "Paste every pending comment into the agent's input and press Enter."
  (interactive)
  (jr/rex-relay-send t))

;;;; The comment list

(defvar-keymap jr/rex-relay-list-mode-map
  :doc "Keys of the pending comments list."
  "RET" #'jr/rex-relay-list-visit
  "e" #'jr/rex-relay-edit
  "d" #'jr/rex-relay-delete)

(define-derived-mode jr/rex-relay-list-mode tabulated-list-mode "Relay"
  "The pending rex-relay comments.
\\<jr/rex-relay-list-mode-map>\\[jr/rex-relay-list-visit] jumps to one, \
\\[jr/rex-relay-edit] edits it, \\[jr/rex-relay-delete] deletes it."
  (setq tabulated-list-format [("Location" 50 t) ("Comment" 0 nil)]
        header-line-format nil)
  (tabulated-list-init-header)
  (setq header-line-format " RET: jump  e: edit  d: delete  q: quit"))

(defun jr/rex-relay--list-refresh ()
  "Redraw the comment list, if it is open."
  (when-let* ((buffer (get-buffer "*rex-relay comments*")))
    (with-current-buffer buffer
      (setq tabulated-list-entries
            (mapcar (lambda (e)
                      (list (plist-get e :overlay)
                            (vector (jr/rex-relay--location (plist-get e :file) (plist-get e :start)
                                                            (plist-get e :end) default-directory)
                                    (plist-get e :text))))
                    (jr/rex-relay--entries)))
      (tabulated-list-print t))))

(defun jr/rex-relay-list ()
  "List the pending comments."
  (interactive)
  (let ((dir (or (and (fboundp 'doom-project-root) (doom-project-root)) default-directory)))
    (with-current-buffer (get-buffer-create "*rex-relay comments*")
      (jr/rex-relay-list-mode)
      (setq default-directory dir))
    (jr/rex-relay--list-refresh)
    (pop-to-buffer "*rex-relay comments*")))

(defun jr/rex-relay-list-visit ()
  "Jump to the comment under point."
  (interactive)
  (let ((ov (or (tabulated-list-get-id) (user-error "rex-relay: no comment here"))))
    (pop-to-buffer (overlay-buffer ov))
    (goto-char (overlay-start ov))))

(after! evil
  (evil-define-key* 'normal jr/rex-relay-list-mode-map
    (kbd "RET") #'jr/rex-relay-list-visit
    "e" #'jr/rex-relay-edit
    "d" #'jr/rex-relay-delete
    "q" #'quit-window
    "gr" #'jr/rex-relay--list-refresh))

;;;; Keys: rex-relay.nvim's, under SPC r

(map! :leader
      (:prefix ("r" . "relay (rex agent)")
       :desc "file:line to agent"         :nv "I" #'jr/rex-relay-ref
       :desc "file:line to agent, focus"  :nv "i" #'jr/rex-relay-ref-focus
       :desc "Copy /abs/path:line"        :nv "y" #'jr/rex-relay-yank
       :desc "Comment line / selection"   :nv "c" #'jr/rex-relay-comment
       :desc "Edit comment here"          :n  "e" #'jr/rex-relay-edit
       :desc "Delete comment here"        :n  "d" #'jr/rex-relay-delete
       :desc "List comments"              :n  "l" #'jr/rex-relay-list
       :desc "Paste comments to agent"    :n  "s" #'jr/rex-relay-send
       :desc "Submit comments to agent"   :n  "S" #'jr/rex-relay-submit
       :desc "Clear comments"             :n  "x" #'jr/rex-relay-clear))

(provide 'config-rex-relay)
;;; config-rex-relay.el ends here
