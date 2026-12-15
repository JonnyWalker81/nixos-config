;;; config-emrex.el --- Emacs windows as Rex panes -*- lexical-binding: t; -*-

;; emrex (https://github.com/Kahnix/emrex) is the Emacs counterpart of
;; neorex. One Emacs daemon runs behind every pane and each Rex pane runs
;; `emacsclient -t', so buffers, the kill ring, undo and LSP are shared.
;; In a Rex pane, C-x 2 / C-x 3 and evil's :split, :vsplit, C-w s, C-w v open
;; real Rex panes; C-x o and C-w h/j/k/l move focus through Rex; closing a Rex
;; pane deletes its window. GUI frames and frames outside Rex are untouched.
;;
;; Start it with the `emrex' command (home-manager, users/common/editors.nix),
;; which runs `emacsclient -t' and starts the daemon when none is running.

(use-package! emrex
  :config
  (emrex-mode 1))

;;; config-emrex.el ends here
