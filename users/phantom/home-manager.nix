{ isWSL, isDarwin, inputs, ... }:

{ config, lib, pkgs, ... }:
let
  isLinux = !isDarwin;

  # Darwin runs home-manager master, which folded git's standalone options into
  # programs.git.settings; NixOS is still on release-25.05. See users/common/git.nix.
  hmNew = lib.versionAtLeast config.home.version.release "26.05";

  common = import ../common {
    inherit config lib pkgs isWSL inputs;
    system = pkgs.stdenv.hostPlatform.system;
  };

  # Commands for home.file.<name>.onChange. Skipped when Rex isn't running; they
  # never fail the rebuild.
  whenRexRuns = commands: lib.mkIf isDarwin ''
    rexCli() { "$HOME/.local/bin/rex" --autostart=false --timeout 5s "$@"; }
    if rexCli server status >/dev/null 2>&1; then
      ${commands}
    fi
  '';

  # The CLI reload is the one that counts and prints any errors; the app's own
  # Reload Config action then shows its message in the window.
  reloadRex = whenRexRuns ''
    if rexCli config reload; then
      echo "Rex config reloaded"
    else
      echo "Rex config NOT reloaded, the old keys stay active: run rex config check"
    fi
    for rexApp in $(rexCli client ls --json 2>/dev/null \
      | ${pkgs.jq}/bin/jq -r '.clients[] | select(.info.kind? == "app") | .client_id'); do
      rexCli -C "$rexApp" do client.config.reload >/dev/null 2>&1 || true
    done
  '';

  # name is the one that `rex api call server.status` lists under plugins.
  restartRexPlugin = name: whenRexRuns ''
    if rexCli api call server.plugin_restart '{"name":"${name}"}' >/dev/null; then
      echo "Rex plugin ${name} restarted"
    else
      echo "Rex plugin ${name} NOT restarted, the old version may still run"
    fi
  '';
in {
  # Import common configuration but with Darwin-specific conditionals
  imports = [ common ../common/ticket.nix ../common/aerc.nix ];

  # Disable Darwin application linking (workaround for home-manager bug)
  targets.darwin.currentHostDefaults."com.apple.controlcenter".BatteryShowPercentage =
    lib.mkIf isDarwin true;

  # Disable the broken application/font linking on Darwin (home-manager bug with buildEnv)
  disabledModules = lib.optionals isDarwin [
    "targets/darwin/linkapps.nix"
    "targets/darwin/fonts.nix"
  ];

  # Note: Do not set nixpkgs.config here when using home-manager.useGlobalPkgs = true
  # The allowUnsupportedSystem setting is now in the system-level darwin.nix

  # User-specific git configuration for phantom. Both the identity and the macOS
  # credential helper land here: Nix attrsets cannot define `programs.git`
  # twice, so the Darwin override is merged in rather than living down in the
  # Darwin section.
  programs.git = lib.mkMerge [
    (if hmNew then {
      settings.user.email = "jonnyrpi@gmail.com";
    } else {
      userEmail = "jonnyrpi@gmail.com";
    })

    # Repos with a JoinCAD remote use the work address, wherever they are cloned.
    {
      includes = map (url: {
        condition = "hasconfig:remote.*.url:${url}";
        contents.user.email = "jon@join.build";
      }) [ "git@github.com:JoinCAD/**" "https://github.com/JoinCAD/**" ];
    }

    (lib.mkIf isDarwin (if hmNew then {
      settings.credential.helper = lib.mkForce "osxkeychain";
    } else {
      extraConfig.credential.helper = lib.mkForce "osxkeychain";
    }))
  ];

  # --- Darwin-only configuration ---

  # macOS-specific shell aliases
  home.shellAliases = lib.mkIf isDarwin {
    # Darwin rebuild shortcuts
    dm = "sudo darwin-rebuild switch --flake ~/nixos-config#macbook-phantom";
    dh = "home-manager switch --flake ~/nixos-config#macbook-phantom";
    # Rebuild this Mac, commit and push, then rebuild cipher and contabo.
    sr = "~/nixos-config/scripts/sync-rebuild.sh 'updated config'";

    # macOS-specific aliases
    brewup = "brew update && brew upgrade";
    finder = "open -a Finder";

    # Second Claude Code account, with its own login, settings and history
    claude-join = "CLAUDE_CONFIG_DIR=$HOME/.claude-join claude";

    # Forward the komodo UI (3000) and API (3001) from the contabo VPS.
    # The komodo_forward action is defined in users/rex/init.lua.
    komodo-fwd = "rex do komodo_forward";

    # Override Linux-specific aliases for macOS
    pbcopy = lib.mkForce "pbcopy"; # Use native macOS pbcopy
    pbpaste = lib.mkForce "pbpaste"; # Use native macOS pbpaste

    # Point `vim` at the nixvim wrapper. On Darwin, home-manager uses
    # `useUserPackages=false` and installs home.packages into ~/.nix-profile
    # via `nix profile`, so that's where the real nvim binary lives.
    vim = lib.mkForce "$HOME/.nix-profile/bin/nvim";
  };

  # macOS-specific packages (in addition to common.nix)
  home.packages = lib.mkIf isDarwin (with pkgs; [
    # macOS-specific development tools
    rectangle # Window management
    nixvim # Neovim built from the cipher-nixvim flake input

    # Native macOS alternatives to Linux tools
    # (common.nix handles the platform-agnostic tools)
  ]);

  # Override/disable Linux-specific configurations
  programs.waybar = lib.mkIf isDarwin (lib.mkForce { enable = false; });

  # Disable all Wayland/Hyprland configurations on Darwin
  wayland.windowManager.hyprland.enable = lib.mkIf isDarwin (lib.mkForce false);

  # macOS-specific session variables
  home.sessionVariables = lib.mkIf isDarwin {
    # Override Linux-specific variables
    BROWSER = "open";

    # Remove the Linux SSH agent path override - let macOS handle it
    # SSH_AUTH_SOCK is managed by macOS launchd
  };

  # Ensure home-manager-installed packages are found before homebrew.
  # On Darwin we use useUserPackages=false, so home.packages land in
  # ~/.nix-profile via `nix profile install` — not in the home-manager
  # state profile. Pointing PATH there avoids shadowing with a stale
  # home-manager-path/bin that `nix profile` never updates.
  home.sessionPath = lib.mkIf isDarwin [ "$HOME/.nix-profile/bin" ];

  # Expose the Rex CLI (shipped inside Rex Beta.app) on PATH. The `Current`
  # symlink is maintained by the Rex app, so mkOutOfStoreSymlink keeps this
  # pointing at whatever version is installed without a rebuild.
  home.file.".local/bin/rex" = lib.mkIf isDarwin {
    source = config.lib.file.mkOutOfStoreSymlink
      "/Users/phantom/Library/Application Support/com.superlogical.rex/RexServer/Versions/Current/Rex Server.app/Contents/MacOS/rex";
  };

  # Rex keeps what it has loaded until it is told otherwise, so tell it when a
  # rebuild changes one of these files. A plugin that is a program of its own is
  # restarted, and Rex brings its panes back. A new plugin needs a line here.
  home.file.".config/rex/init.lua".onChange = reloadRex;
  home.file.".config/rex/rexmail.lua".onChange = reloadRex;
  home.file.".config/rex/rexscout.lua".onChange = reloadRex;
  home.file.".config/rex/leaf.lua".onChange = reloadRex;
  home.file.".config/rex/plannotator/annotate.lua".onChange = reloadRex;
  home.file.".local/bin/rex-mail".onChange = restartRexPlugin "rexmail";

  # Spaceman window manager config; the app is a Homebrew cask in darwin.nix.
  # Spaceman reloads it on change. Edits made in Spaceman's Settings replace
  # this symlink and are moved aside (*.hm-backup) on the next rebuild, so
  # keep changes in users/spaceman/config.toml.
  home.file."Library/Application Support/Spaceman/config.toml" = lib.mkIf isDarwin {
    source = ../spaceman/config.toml;
  };

  # macOS-specific services (disable Linux systemd services)
  systemd.user.services = lib.mkIf isDarwin (lib.mkForce { });

  # macOS Terminal and shell optimization
  programs.alacritty.settings = lib.mkIf isDarwin {
    window = {
      decorations = "buttonless";
      option_as_alt = "Both";
    };

    key_bindings = [
      {
        key = "C";
        mods = "Command";
        action = "Copy";
      }
      {
        key = "V";
        mods = "Command";
        action = "Paste";
      }
      {
        key = "Q";
        mods = "Command";
        action = "Quit";
      }
      {
        key = "N";
        mods = "Command";
        action = "SpawnNewInstance";
      }
    ];
  };

  # macOS git settings (credential.helper = osxkeychain) are merged into the
  # programs.git definition above.

  # SSH configuration for macOS
  programs.ssh.extraConfig = lib.mkIf isDarwin ''
    # macOS-specific SSH settings
    UseKeychain yes
    AddKeysToAgent yes

    # Store SSH keys in macOS Keychain
    IdentityFile ~/.ssh/id_ed25519
    IdentityFile ~/.ssh/id_rsa
  '';

  # Ensure direnv works properly on macOS
  programs.direnv = lib.mkIf isDarwin {
    enable = true;
    nix-direnv.enable = true;
    enableZshIntegration = true;
  };

  # Disable X11/Linux cursor configuration on macOS
  home.pointerCursor = lib.mkIf isLinux {
    enable = true;
    name = "Adwaita";
    package = pkgs.adwaita-icon-theme;
    size = 32;
    x11.enable = true;
  };
}
