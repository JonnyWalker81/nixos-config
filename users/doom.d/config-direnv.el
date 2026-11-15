;;; config-direnv.el --- envrc/direnv hardening -*- lexical-binding: t; -*-

;; ============================================================================
;; ENVRC / DIRENV HARDENING
;; ============================================================================
;; Doom's `:tools direnv' module drives direnv through envrc. Three properties
;; of envrc 0.12 combine into an indefinite Emacs freeze on save; each form
;; below breaks one link of that chain.

(after! envrc
  ;; 1. `envrc--maybe-wait' blocks in `sleep-for' for as long as a direnv export
  ;;    claims to be running, and with `envrc-async' nil there is no upper
  ;;    bound -- only C-g escapes. Cap the wait instead.
  (setq envrc-async 2)

  ;; 2. `envrc--env-dir-p' treats any directory holding a bare `.env' as its own
  ;;    direnv environment. direnv does not: run `direnv status' inside
  ;;    komodo/services/tools/komodo-cli (which ships a `.env') and it reports
  ;;    the repo-root `.envrc' as the active RC. That disagreement conjures a
  ;;    phantom environment per dotenv file. Match direnv: only `.envrc' counts.
  (defun jr/envrc--env-dir-p (dir)
    "Return non-nil if DIR holds a `.envrc', ignoring bare `.env' files."
    (file-exists-p (expand-file-name ".envrc" dir)))
  (advice-add 'envrc--env-dir-p :override #'jr/envrc--env-dir-p)

  ;; 3. `envrc--direnv-export' sets the status to `running' *before* its
  ;;    synchronous `direnv status --json' call. A C-g (or an error) in that
  ;;    window leaves the status pinned at `running' with no live process, and
  ;;    `envrc--get-current-env-or-run-direnv' then takes its "will wait for
  ;;    existing process" branch forever without ever starting one. Every new
  ;;    buffer under that directory -- including the `*apheleia-<fmt>-log*' and
  ;;    ` *diff-hl-diff*' buffers that a format-on-save creates -- hangs on it.
  ;;    Detect the stale status so the normal code path re-exports.
  (defun jr/envrc--export-process (buf)
    "The `direnv export' process of BUF, ignoring its stderr pipe."
    (seq-find (lambda (p) (and (eq (process-buffer p) buf)
                               (eq (process-type p) 'real)))
              (process-list)))

  (defun jr/envrc--unwedge-stale-running (&rest _)
    "Clear a direnv status stuck at `running' with no live process."
    (when-let* ((dir (envrc--find-env-dir))
                (buf (get-buffer (envrc--direnv-buffer-name dir))))
      (with-current-buffer buf
        (when (and (eq envrc--direnv-status 'running)
                   (not (process-live-p (jr/envrc--export-process buf))))
          (setq envrc--direnv-status nil)))))
  (advice-add 'envrc--get-current-env-or-run-direnv
              :before #'jr/envrc--unwedge-stale-running)

  ;; 4. The stale-status check above only covers an export that never started.
  ;;    A `direnv export json' can also start and then never exit: one launched
  ;;    by this Emacs sat idle for 95 minutes, no children, holding the repo
  ;;    `.envrc' open, which pinned the status at `running' for the whole
  ;;    session. envrc has no timeout of its own, so give it one -- killing the
  ;;    process makes the sentinel fire and settles the status on `error'.
  (defvar jr/envrc-export-timeout 30
    "Seconds before a direnv export is considered hung and killed.")

  (defun jr/envrc--arm-export-watchdog (&rest _)
    "Kill a direnv export that outlives `jr/envrc-export-timeout'."
    (when-let* ((buf (current-buffer))
                (proc (jr/envrc--export-process buf)))
      (run-at-time
       jr/envrc-export-timeout nil
       (lambda ()
         (when (and (buffer-live-p buf) (process-live-p proc))
           (message "envrc: direnv export in %s exceeded %ss; killing it"
                    (buffer-name buf) jr/envrc-export-timeout)
           (kill-process proc))))))
  (advice-add 'envrc--direnv-export :after #'jr/envrc--arm-export-watchdog)

  ;; 5. envrc runs direnv with `:stderr' pointed at the same buffer, which adds
  ;;    a "direnv stderr" pipe process that can outlive the export.
  ;;    `envrc--direnv-export' then picks the pipe up via `get-buffer-process'
  ;;    and `kill-process' on it signals "Process direnv stderr is not a
  ;;    subprocess", aborting the export (and whatever triggered it -- seen
  ;;    surfacing from diff-hl and apheleia). Drop orphaned pipes first.
  (defun jr/envrc--drop-orphan-stderr-pipes (&rest _)
    "Delete stderr pipes left in the direnv buffer by finished exports."
    (unless (process-live-p (jr/envrc--export-process (current-buffer)))
      (dolist (p (process-list))
        (when (and (eq (process-buffer p) (current-buffer))
                   (eq (process-type p) 'pipe))
          (delete-process p)))))
  (advice-add 'envrc--direnv-export :before #'jr/envrc--drop-orphan-stderr-pipes)

  ;; 6. Doom's `+direnv--restart-lsp-servers-a' restarts every LSP server in
  ;;    the env dir after *every* successful export. envrc re-exports whenever
  ;;    the global `process-environment' is no longer `eq' to the one it
  ;;    recorded, which ordinary saves trigger here, so gopls was bounced
  ;;    repeatedly; its shutdown times out, gets killed, and the restarts
  ;;    overlap until buffers end up attached to no workspace and `gd' falls
  ;;    through to etags. Disable it: after a genuine .envrc/flake change, run
  ;;    `envrc-reload' and then `lsp-workspace-restart' by hand.
  (advice-add '+direnv--restart-lsp-servers-a :override #'ignore)

  ;; 7. With the 2s cap from (1), a slow flake export continues async while
  ;;    `lsp-deferred' starts the server with the pre-direnv `exec-path': no
  ;;    gopls, so lsp-mode offers to `go install' it, which then fails on a
  ;;    missing gcc. And a failed export is cached as `error' for the env dir,
  ;;    so every later buffer re-uses the failure. Retry a cached error when a
  ;;    file is visited (not for apheleia/diff-hl scratch buffers), and hold
  ;;    `lsp' until this buffer's export has landed.
  (defun jr/envrc--retry-cached-error (&rest _)
    "Re-run direnv for a file buffer whose env dir last exported with an error."
    (when-let* ((buffer-file-name)
                (dir (envrc--find-env-dir))
                (buf (get-buffer (envrc--direnv-buffer-name dir))))
      (with-current-buffer buf
        (when (eq envrc--direnv-status 'error)
          (setq envrc--direnv-status nil)))))
  (advice-add 'envrc--get-current-env-or-run-direnv
              :before #'jr/envrc--retry-cached-error)

  (defvar-local jr/envrc--lsp-pending nil
    "Non-nil when `lsp' was held back until direnv finishes for this buffer.")

  (defun jr/envrc--hold-lsp-a (fn &rest args)
    "Call FN (`lsp') with ARGS only once this buffer's direnv env is applied."
    (if (and (bound-and-true-p envrc-mode)
             (or envrc--running (eq envrc--status 'error)))
        (setq jr/envrc--lsp-pending t)
      (apply fn args)))
  (advice-add 'lsp :around #'jr/envrc--hold-lsp-a)

  (defun jr/envrc--start-held-lsp-a (buf &rest _)
    "Start the `lsp' held back in BUF once its direnv export succeeded."
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (when (and jr/envrc--lsp-pending
                   (not envrc--running)
                   (not (eq envrc--status 'error)))
          (setq jr/envrc--lsp-pending nil)
          (lsp-deferred)))))
  (advice-add 'envrc--apply :after #'jr/envrc--start-held-lsp-a))

(provide 'config-direnv)
;;; config-direnv.el ends here
