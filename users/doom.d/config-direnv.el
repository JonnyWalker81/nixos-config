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
  (defun jr/envrc--unwedge-stale-running (&rest _)
    "Clear a direnv status stuck at `running' with no live process."
    (when-let* ((dir (envrc--find-env-dir))
                (buf (get-buffer (envrc--direnv-buffer-name dir))))
      (with-current-buffer buf
        (when (and (eq envrc--direnv-status 'running)
                   (not (process-live-p (get-buffer-process buf))))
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
                (proc (get-buffer-process buf)))
      (run-at-time
       jr/envrc-export-timeout nil
       (lambda ()
         (when (and (buffer-live-p buf) (process-live-p proc))
           (message "envrc: direnv export in %s exceeded %ss; killing it"
                    (buffer-name buf) jr/envrc-export-timeout)
           (kill-process proc))))))
  (advice-add 'envrc--direnv-export :after #'jr/envrc--arm-export-watchdog)

  ;; 5. Doom's `+direnv--restart-lsp-servers-a' restarts every LSP server in
  ;;    the env dir after *any* successful export. envrc re-exports whenever
  ;;    the global `process-environment' is no longer `eq' to the one it
  ;;    recorded -- a `let' around `process-environment' is enough -- so an
  ;;    unchanged environment still bounced gopls, twice back to back, and the
  ;;    overlapping restarts left it stuck at "starting". Only restart when
  ;;    the exported variables actually changed (DIRENV_* bookkeeping aside).
  (defvar-local jr/envrc--lsp-env nil
    "Exported environment the LSP servers of this env dir last started with.")

  (defun jr/envrc--comparable-env (result)
    "RESULT from `direnv export json', minus direnv's own bookkeeping vars."
    (sort (seq-remove (lambda (kv) (string-prefix-p "DIRENV_" (car kv)))
                      (copy-sequence result))
          (lambda (a b) (string< (car a) (car b)))))

  (defun jr/direnv--restart-lsp-only-on-change-a (fn status)
    "Call FN (Doom's LSP restart) for STATUS only if the env really changed."
    (if (not (eq status 'success))
        (funcall fn status)
      (let ((env (jr/envrc--comparable-env envrc--direnv-result)))
        (unless (equal env jr/envrc--lsp-env)
          (setq jr/envrc--lsp-env env)
          (funcall fn status)))))
  (advice-add '+direnv--restart-lsp-servers-a
              :around #'jr/direnv--restart-lsp-only-on-change-a))

(provide 'config-direnv)
;;; config-direnv.el ends here
