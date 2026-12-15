{ config, lib, pkgs, ... }:

{
  # Make nvim set the terminal title to "<file> - nvim (<cwd>)" so Rex tabs
  # (and other terminals) reflect the editing session instead of just "nvim".
  # Dropped into after/plugin/ so it layers on top of the nixvim flake config.
  home.file.".config/nvim/after/plugin/rex-title.lua".text = ''
    vim.o.title = true
    vim.o.titlestring = '%t - nvim (%{fnamemodify(getcwd(), ":~")})'
  '';

  programs.emacs = {
    enable = true;
    package = if pkgs.stdenv.hostPlatform.isDarwin then
      pkgs.emacs-unstable # Emacs 31.x with Cocoa GUI and native-comp support
    else
      pkgs.emacs;
    extraPackages = (epkgs: [ epkgs.vterm epkgs.jinx ]);
    extraConfig = ''
      ;; Set up SSH agent environment based on system type
      (cond
       ;; macOS: Find the launchd SSH agent socket dynamically
       ((eq system-type 'darwin)
        (let ((sock (shell-command-to-string
                     "ls /private/tmp/com.apple.launchd.*/Listeners 2>/dev/null | head -1 | tr -d '\n'")))
          (when (and sock (not (string-empty-p sock)) (file-exists-p sock))
            (setenv "SSH_AUTH_SOCK" sock))))
       ;; Linux: Use systemd user environment or fallback to hardcoded path
       ((eq system-type 'gnu/linux)
        (if (executable-find "systemctl")
            (let ((ssh-auth-sock (shell-command-to-string "systemctl --user show-environment | grep SSH_AUTH_SOCK | cut -d'=' -f2-")))
              (when (and ssh-auth-sock (not (string-empty-p (string-trim ssh-auth-sock))))
                (setenv "SSH_AUTH_SOCK" (string-trim ssh-auth-sock))))
          (setenv "SSH_AUTH_SOCK" "/run/user/1000/ssh-agent"))))

    '';
  };

  # emrex (users/doom.d/config-emrex.el): Emacs windows as Rex panes, the
  # Emacs side of neorex. `emrex [file...]` in a Rex pane opens a terminal
  # frame on the Emacs daemon; -a '' starts the daemon first if none runs.
  home.packages = [
    (pkgs.writeShellScriptBin "emrex" ''
      exec ${config.programs.emacs.finalPackage}/bin/emacsclient -t -a "" "$@"
    '')
  ];
}
