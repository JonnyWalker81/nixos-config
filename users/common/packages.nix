{
  config,
  lib,
  pkgs,
  inputs,
  ...
}:

{
  home.packages = [
    # Programming fonts
    pkgs.cascadia-code
    pkgs.jetbrains-mono
    pkgs.victor-mono
    pkgs.input-fonts
    (if pkgs.stdenv.hostPlatform.isDarwin then pkgs.iosevka-bin else pkgs.iosevka)
    pkgs.ripgrep
    pkgs.fd
    pkgs.monaspace
    pkgs.zoxide
    pkgs.bat
    pkgs.delta
    pkgs.jq
    pkgs.eza
    pkgs.fzf
    pkgs.k9s
    pkgs.procs
    pkgs.graphviz
    pkgs.fira-code
    pkgs.fira-code-symbols
    pkgs.llvm
    pkgs.bind
    pkgs.pandoc
    pkgs.terraform-ls
    pkgs.tree-sitter
    pkgs.file
    pkgs.nil
    pkgs.nixpkgs-fmt
    # nixpkgs flipped these names: through 25.05 `nixfmt` is the deprecated
    # classic formatter and `nixfmt-rfc-style` is the RFC 166 one; from 26.05
    # `nixfmt` is the RFC 166 formatter and `nixfmt-rfc-style` the alias.
    # Either way this resolves to the RFC 166 formatter without a warning.
    (if lib.versionAtLeast lib.version "26.05" then
      pkgs.nixfmt
    else
      pkgs.nixfmt-rfc-style)
    pkgs.shfmt
    (pkgs.python3.withPackages (
      p:
      with p;
      [
        epc
        orjson
        sexpdata
        six
        setuptools
        paramiko
      ]
      ++ lib.optionals (!pkgs.stdenv.hostPlatform.isDarwin) [ rapidfuzz ]
    ))

    pkgs.difftastic
    pkgs.nixd

    # Spell-checking stack for Emacs jinx (compiles jinx-mod against libenchant
    # at runtime). pkg-config lets jinx discover enchant's headers/libs from
    # the Nix store instead of falling back to /usr/{local,}/include paths that
    # don't exist on macOS.
    pkgs.pkg-config
    pkgs.enchant
    pkgs.hunspell
    pkgs.hunspellDicts.en-us
    pkgs.luaformatter
    pkgs.lua-language-server
    pkgs.stylua
    pkgs.sql-formatter
    pkgs.typescript-language-server
    pkgs.sqls
    pkgs.yazi
    pkgs.superfile

    pkgs.claude-code
    pkgs.opencode
    pkgs.codex
    pkgs.pi-coding-agent

    # herdr: terminal workspace manager for AI coding agents,
    # plus the herd-claude launcher (spawn many Claude instances at once)
    pkgs.herdr
    pkgs.herd-claude
    pkgs.gh
  ]
  ++ lib.optionals (!pkgs.stdenv.hostPlatform.isDarwin) [
    # Packages with wayland dependencies (Linux only)
    pkgs.qemu
    pkgs.pgmanage
    pkgs.pgadmin4
    pkgs.nixvim # Neovim with cipher-nixvim config (has wayland clipboard deps)
    pkgs.libreoffice
    pkgs.chromium
    pkgs.rustup
    pkgs.clang
    pkgs.just
    pkgs.docker-compose
    pkgs.postgresql_15 # 14 was removed in 26.11 (EOL); 15 is the closest supported client
    pkgs.feh
    pkgs.xplr
    pkgs.kitty
    pkgs.font-awesome_5
    pkgs.powerline-fonts
    pkgs.powerline-symbols
    pkgs.openssl
    pkgs.lsof
    pkgs.gnupg
    pkgs.pinentry-all
    pkgs.croc
    pkgs.bottom
    pkgs.kubernetes-helm
    pkgs.unzip
    pkgs.lapce
    pkgs.terraform

    pkgs.sqlite
    pkgs.acpi
    pkgs.golangci-lint
    pkgs.kubernetes
    pkgs.pcmanfm
    pkgs.nemo
    pkgs.rofi
    pkgs.vscode
    pkgs.haskellPackages.libmpd
    pkgs.haskellPackages.xmobar
    pkgs.nyxt
    pkgs.ssm-session-manager-plugin
    pkgs.bun
    pkgs.wezterm
    pkgs.ghostty # Now using nixpkgs version which supports macOS
    pkgs.zellij
    pkgs.gtk3
    pkgs.teller
    pkgs.warp-terminal
    pkgs.google-chrome # official arm64 Linux build (unfree)
    pkgs.fastfetch

    # CLI tools that used to be `cargo install`ed into ~/.cargo/bin. Those
    # binaries' ELF interpreter is a store glibc, so every nixpkgs upgrade + GC
    # left them failing with a bare "No such file or directory".
    pkgs.atuin
    pkgs.cargo-cache
    pkgs.cargo-generate
    pkgs.cargo-insta
    pkgs.gex
    pkgs.helix
    pkgs.oxdraw
    pkgs.presenterm
    pkgs.libossp_uuid # `uuid` (v4: `uuid -v4`); kodumaro-uuid-cli isn't packaged
    inputs.query-crafter.packages.${pkgs.stdenv.hostPlatform.system}.default
    # `qc` short name: the extra [[bin]] only exists in query-crafter's
    # uncommitted local work, not in the pushed revision this flake builds.
    (pkgs.writeShellScriptBin "qc" ''
      exec ${
        inputs.query-crafter.packages.${pkgs.stdenv.hostPlatform.system}.default
      }/bin/query-crafter "$@"
    '')

    # Omarchy-style DWM/X11 desktop tools
    pkgs.sxhkd # Super-key hotkey daemon (Omarchy binds; DWM keeps Alt/Mod1)
    pkgs.xdotool # command menu fires DWM Alt-chords (togglegaps/togglebar)
    pkgs.libnotify
    pkgs.haskellPackages.greenclip # clipboard history (browsed via rofi)
    pkgs.papirus-icon-theme # icon theme for rofi drun
    pkgs.omarchy-menu # command palette + power menu (pkgs/omarchy-menu.nix)
    pkgs.omarchy-keys # keybinding cheatsheet (pkgs/omarchy-keys.nix)
    (pkgs.polybar.override { pulseSupport = true; }) # Omarchy single top bar

    # Wayland/Hyprland tools (Linux only)
    pkgs.waybar
    pkgs.wl-clipboard # Essential for Wayland clipboard
    pkgs.maim # Screenshot tool (X11, Linux-only)
    pkgs.xclip # Essential for X11 clipboard compatibility
    pkgs.awww
    pkgs.wofi
    pkgs.cliphist # Clipboard history manager
    pkgs.grim
    pkgs.slurp
    pkgs.swaylock
    pkgs.swayidle
    pkgs.swaynotificationcenter
  ]
  # neorex: Rex-native Neovim frontend. Run `neorex [file...]` in a Rex pane:
  # one background nvim (the one on PATH) whose windows are real Rex panes.
  # Upstream builds only x86_64-linux, aarch64-linux and aarch64-darwin, so
  # the Intel-Mac vm-darwin host skips it instead of failing to evaluate.
  #
  # Patched: neorex reads terminal replies in DCS form (XTVERSION's
  # `ESC P >|rex … ESC \`, which Neovim asks for) as keystrokes. Over a remote
  # Rex server the reply lands after a picker opens, drops it out of insert
  # mode and runs "rex 1.0.2…" as normal-mode commands. Drop the patch once
  # upstream ignores DCS/APC strings like it does OSC.
  # Also patched: a floating pane is sized from its floats with Rex's frame
  # taken out of it, so a bordered one-line input (vim.ui.input, rex-relay's
  # comment box, LSP rename) got a 1-row pane and showed only its top border.
  # Short floats now get the frame added on instead.
  ++ lib.optionals (inputs.neorex.packages ? ${pkgs.stdenv.hostPlatform.system}) [
    (inputs.neorex.packages.${pkgs.stdenv.hostPlatform.system}.default.overrideAttrs (old: {
      patches = (old.patches or [ ]) ++ [
        ../../pkgs/patches/neorex-ignore-dcs-replies.patch
        ../../pkgs/patches/neorex-fit-short-floats.patch
      ];
    }))
  ];
}
