;; -*- no-byte-compile: t; -*-
;;; $DOOMDIR/packages.el

;; This is where you install packages, by declaring them with the `package!'
;; macro, then running 'doom refresh' on the command line. You'll need to
;; restart Emacs for your changes to take effect! Or at least, run M-x
;; `doom/reload'.
;;
;; WARNING: Don't disable core packages listed in ~/.emacs.d/core/packages.el.
;; Doom requires these, and disabling them may have terrible side effects.
;;
;; Here are a couple examples:

;; All of Doom's packages are pinned to a specific commit, and updated from
;; release to release. To un-pin all packages and live on the edge, do:
                                        ;(setq doom-pinned-packages nil)

;; ...but to unpin a single package:
                                        ;(package! pinned-package :pin nil)

;; To install SOME-PACKAGE from MELPA, ELPA or emacsmirror:
                                        ;(package! some-package)

;; To install a package directly from a particular repo, you'll need to specify
;; a `:recipe'. You'll find documentation on what `:recipe' accepts here:
;; https://github.com/raxod502/straight.el#the-recipe-format
                                        ;(package! another-package
                                        ;  :recipe (:host github :repo "username/repo"))

;; If the package you are trying to install does not contain a PACKAGENAME.el
;; file, or is located in a subdirectory of the repo, you'll need to specify
;; `:files' in the `:recipe':
                                        ;(package! this-package
                                        ;  :recipe (:host github :repo "username/repo"
                                        ;           :files ("some-file.el" "src/lisp/*.el")))

;; If you'd like to disable a package included with Doom, for whatever reason,
;; you can do so here with the `:disable' property:
                                        ;(package! builtin-package :disable t)

;; You can override the recipe of a built in package without having to specify
;; all the properties for `:recipe'. These will inherit the rest of its recipe
;; from Doom or MELPA/ELPA/Emacsmirror:
                                        ;(package! builtin-package :recipe (:nonrecursive t))
                                        ;(package! builtin-package-2 :recipe (:repo "myfork/package"))

;; Specify a `:branch' to install a package from a particular branch or tag.
;; This is required for some packages whose default branch isn't 'master' (which
;; our package manager can't deal with; see raxod502/straight.el#279)
                                        ;(package! builtin-package :recipe (:branch "develop"))
                                        ;
;; (unpin! tree-sitter)
;; (unpin! tree-sitter-langs)
;; (unpin! tree-sitter-indent)

;; (unpin! tuareg)
(unpin! magit forge transient)
                                        ; (package! magit :pin "48818355728c48d986d74dde8b1e9fba25f0fd53")
;; (package! forge :pin "c498fed98a6df8adca33e87433b4084c0340fb4a")

;; (package! flycheck)
(package! graphql-mode)
;; Rust development packages
(package! rustic)
(package! cargo)
(package! flycheck-rust)
(package! toml-mode)
;; (package! lsp-mode)
;; (package! lsp-ui)
(package! dockerfile-mode)
(package! protobuf-mode)
;; (package! prettier-js-mode)

;; (package! flycheck-inline)

(package! org-super-agenda)

;; rjsx-mode, typescript-mode, web-mode, tide, company, yasnippet, import-js, prettier-js
;; (package! rjsx-mode)
;; (package! import-mode)
;; (package! prettier-js)
(package! autopair)
(package! elfeed-org)
(package! elfeed-goodies)

(package! modus-themes)
(package! ef-themes)

;; Popular dark themes (catalog for the SPC t T switcher); all on MELPA, no recipe needed
(package! catppuccin-theme)   ; Mocha/Macchiato/Frappé dark flavors
(package! kaolin-themes)      ; kaolin-dark, kaolin-ocean, kaolin-eclipse, ...
(package! gruvbox-theme)      ; canonical standalone Gruvbox (vs bundled doom-gruvbox)
(package! nord-theme)         ; canonical standalone Nord
(package! nordic-night-theme) ; Nord-family: darker, higher-contrast (nordic-night / nordic-midnight)
(package! zenburn-theme)      ; canonical standalone Zenburn

(package! compline-theme
  :recipe (:host github
           :repo "joshuablais/compline"
           :branch "main"
           :files ("doom emacs/compline-theme.el"
                   "doom emacs/lauds-theme.el")))

(package! go-tag)
(package! exec-path-from-shell)

;; (package! vertico)
;; (package! orderless)
;; (package! marginalia)

;; (package! selectrum)

(package! visual-regexp)
(package! visual-regexp-steroids)

                                        ; (package! magit-circleci)
(package! lusty-explorer)

(package! smooth-scrolling)
(package! super-save)

(package! zig-mode)

(package! affe)

(package! blamer)

(package! eyebrowse)

(package! go-playground)
(package! gotest)
;; (package! go-mode)

(package! tree-sitter)
(package! tree-sitter-langs)

(package! flycheck-golangci-lint)

(package! just-mode)

(package! denote)
(package! org-roam-ui)

;; (package! window-stool :recipe (:host github :repo "jaszhe/window-stool" :files ("*.el")))

(package! dap-mode)

(package! fold-this)
;; (package! caml-mode)

(package! dired-preview)

(package! edbi)
(package! lispy)
(package! elisp-autofmt)

(package! copilot
  :recipe (:host github :repo "copilot-emacs/copilot.el" :files ("*.el" "dist")))

;; (package! gleam-mode
;;   :recipe (:host github :repo "gleam-lang/gleam-mode" :files ("*.el")))

;; (package! gleam-mode
;;   :recipe (:local-repo "~/Repositories/gleam-mode"))

(package! tree-sitter-indent
  :recipe (:local-repo "~/Repositories/tree-sitter-indent")
  )
;; (straight-use-package
;; '(tree-sitter-indent :type git
;; :repo "https://codeberg.org/FelipeLema/tree-sitter-indent.el.git"
;; :branch "main"
;; :files ("tree-sitter-indent.el")))

                                        ; (package! code-review)

;; (when (package! lsp-bridge
;;         :recipe (:host github
;;                  ;; :repo "manateelazycat/lsp-bridge"
;;                  :repo "JonnyWalker81/lsp-bridge"
;;                  :branch "master"
;;                  :files ("*.el" "*.py" "acm" "core" "langserver" "multiserver" "resources")
;;                  ;; do not perform byte compilation or native compilation for lsp-bridge
;;                  :build (:not compile)))
;;   (package! markdown-mode)
;;   (package! yasnippet)
;;   (package! tempel)
;;   )

;; (package! indent-guide
;;   :recipe (:host github
;;            :repo "zk-phi/indent-guide"
;;            :branch "master"
;;            :files ("*.el")
;;            ))

(package! highlight-indent-guides)

(package! shfmt
  :recipe (:host github
           :repo "purcell/emacs-shfmt"
           :branch "main"
           :files ("*.el")
           )
  )

(package! tokyo-theme
  :recipe (:host github
           :repo "rawleyfowler/tokyo-theme.el"
           :branch "main"
           :files ("*.el")
           )
  )

;; (package! rose-pine-doom-emacs
;;           :recipe (:host github
;;                    :repo "donniebreve/rose-pine-doom-emacs"
;;                    :branch "main"
;;                    :files ("*.el")
;;                    )
;;           )

(package! treesit-auto)

(package! jenkinsfile-mode)

(package! ox-pandoc)
(package! ox-reveal)
(package! org-re-reveal)

(package! jinx)

(package! verb)
(package! org-present)

(package! gptel :recipe (:nonrecursive t))

(package! elysium)

(package! treesitter-context
  :recipe (:host github :repo "zbelial/treesitter-context.el"))

(package! topsy)

(package! direnv)
(package! nix-mode)

(package! claude-code
  :recipe (:type git :host github :repo "stevemolitor/claude-code.el" :branch "main"
           :files ("*.el" (:exclude "demo.gif")))
  )

(package! emacs-claude-code
  :recipe (:type git :host github :repo "ywatanabe1989/emacs-claude-code" :branch "main"
           :files ("*.el"))
  )

;; D2 diagram support for org-babel
(package! ob-d2
  :recipe (:type git :host github :repo "xcapaldi/ob-d2" :branch "main"
           :files ("*.el"))
  )

;; Mermaid diagram support for org-babel
(package! ob-mermaid
  :recipe (:type git :host github :repo "arnm/ob-mermaid" :branch "master"
           :files ("*.el"))
  )

;; Terminal management packages
(package! multi-vterm)
(package! popper)  ; For better popup window management
(package! eat)     ; Alternative terminal emulator

;; Email and calendar packages
(package! org-gcal)        ; Google Calendar integration
(package! mu4e-alert)      ; Email notifications
(package! oauth2)          ; OAuth2 authentication
(package! auth-source-pass) ; Pass integration for credentials

;; SQL and multi-mode editing packages
(package! polymode)         ; Multiple major modes in one buffer
(package! edit-indirect)    ; Edit regions in separate buffers
(package! sqlformat         ; SQL formatting support
  :recipe (:host github
           :repo "purcell/sqlformat"
           :branch "main"
           :files ("*.el")))
(package! sql-indent)       ; Better SQL indentation

;; Pull-request-style review of a git diff (file tree, viewed marks, comment threads)
;; Pinned at least to 329f96b, which passes --no-ext-diff: git.nix sets
;; diff.external to difftastic, and without it git diff prints difftastic's
;; side-by-side view, so a review finds no hunks and shows no removed lines.
(package! diff-review
  :recipe (:host github :repo "xiaoxinghu/diff-review")
  :pin "11d991fb150259f1cbf937860c95a77468c7cf70")

;; Jira integration (OrgLife hybrid) — pure elisp; pulls request/dash/s transitively
(package! org-jira)

;; emrex: Emacs windows as real Rex panes (the Emacs side of neorex). Each Rex
;; pane runs `emacsclient -t' against one daemon; see config-emrex.el.
(package! emrex
  :recipe (:host github :repo "Kahnix/emrex")
  :pin "3b126223cebbd03c0af948378bf872313729bb88")

;;; packages.el ends here

;; config-direnv.el is written against envrc's async export (`envrc-async',
;; `envrc--running', `envrc--direnv-status'), which Doom's pin (e4f9fd7)
;; predates: with the pinned one `lsp' signals void-variable envrc--running.
(package! envrc :pin "7c9cbbfd1d43a4e575aa666f3eb7554e37ed049b")
