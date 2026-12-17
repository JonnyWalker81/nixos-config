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
in {

  imports = [ common ../common/ticket.nix ] ++ lib.optionals isLinux [ ../hyprland.nix ];

  # Disable the broken application/font linking on Darwin (home-manager bug with buildEnv)
  disabledModules = lib.optionals isDarwin [
    "targets/darwin/linkapps.nix"
    "targets/darwin/fonts.nix"
  ];

  # Both the identity and the macOS credential helper land here: Nix attrsets
  # cannot define `programs.git` twice, so the Darwin override is merged in
  # rather than living down in the Darwin section.
  programs.git = lib.mkMerge [
    (if hmNew then {
      settings.user.email = "jon@join.build";
    } else {
      userEmail = "jon@join.build";
    })

    (lib.mkIf isDarwin (if hmNew then {
      settings.credential.helper = lib.mkForce "osxkeychain";
    } else {
      extraConfig.credential.helper = lib.mkForce "osxkeychain";
    }))
  ];

  # --- Linux-only configuration ---

  home.file = lib.mkIf isLinux {
    # rofi default theme -> Omarchy Tokyo Night (drun/run/window/clipboard all match)
    ".config/rofi/config.rasi".text = ''
      @theme "/home/cipher/.config/rofi/omarchy.rasi"
    '';
    ".config/rofi/omarchy.rasi" = { source = ../rofi/omarchy.rasi; };

    # Omarchy Super-key hotkey layer + keybinding cheatsheet data
    ".config/sxhkd/sxhkdrc" = { source = ../sxhkd/sxhkdrc; };
    ".config/omarchy/keybindings.list" = { source = ../sxhkd/keybindings.list; };

    # greenclip clipboard-history config (full v4.1 schema; validated)
    ".config/greenclip.toml" = { source = ../greenclip/greenclip.toml; };

    # Omarchy polybar top bar (config + launcher script)
    ".config/polybar/config.ini" = { source = ../polybar/config.ini; };
    ".config/polybar/launch.sh" = {
      source = ../polybar/launch.sh;
      executable = true;
    };

    # herdr (terminal workspace manager for AI coding agents)
    ".config/herdr/config.toml" = { source = ../herdr/config.toml; };

    # Rex server: drop-in that pins --tailscale so rex.service re-enrolls the
    # Rex tailnet node on every restart. The base rex.service/rex.socket units
    # are written imperatively by `rex server install ssh://cipher@...` into
    # ~/.config/systemd/user; this drop-in layers on top so upgrades (which
    # rewrite the base unit) don't lose the flag. The tailnet node identity
    # itself lives in Rex's runtime state and survives restarts once enrolled
    # (one-time: `rex server tailscale on` on cipher, approve the auth URL).
    # %h expands to $HOME; avoids baking /home/cipher into the unit.
    ".config/systemd/user/rex.service.d/tailscale.conf".text = ''
      [Service]
      ExecStart=
      ExecStart=%h/.local/bin/rex server run --log-format text --tailscale
    '';

    # picom config is now managed via services.picom in common.nix

    ".xmonad/xmonad.hs" = { source = ../xmonad/xmonad.hs; };

    ".config/xmobar/.xmobarrc" = { source = ../xmobar/.xmobarrc; };

    # DWM autostart and status bar scripts
    ".local/share/dwm/autostart.sh" = {
      source = ../dwm/autostart.sh;
      executable = true;
    };

    ".local/share/dwm/dwm-statusbar.sh" = {
      source = ../dwm/dwm-statusbar.sh;
      executable = true;
    };

    ".config/waybar/config" = { source = ../waybar/config; };

    ".config/waybar/style.css" = { source = ../waybar/style.css; };

    ".config/wofi/config" = { source = ../wofi/config; };

    ".config/wofi/style.css" = { source = ../wofi/style.css; };

    ".config/awesome/rc.lua" = { source = ../awesome/rc.lua; };

    ".config/awesome/theme.lua" = { source = ../awesome/theme.lua; };

    "scripts/wttr.sh" = {
      source = ../scripts/wttr.sh;
      executable = true;
    };
  };

  programs.go = lib.mkIf isLinux {
    enable = true;
    package =
      inputs.nixpkgs-unstable.legacyPackages.${pkgs.stdenv.hostPlatform.system}.go;
  };

  # picom is now managed via services.picom in common.nix with proper transparency settings

  # Wallpaper setup service (Linux only)
  systemd.user.services = lib.mkMerge [
    (lib.mkIf isLinux {
      wallpaper-setup = {
        Unit = {
          Description = "Setup desktop wallpaper";
          After = [ "graphical-session-pre.target" ];
          PartOf = [ "graphical-session.target" ];
        };
        Service = {
          Type = "oneshot";
          ExecStart =
            "${pkgs.bash}/bin/bash /home/cipher/nixos-config/scripts/setup-wallpaper.sh";
          RemainAfterExit = true;
        };
        Install = { WantedBy = [ "graphical-session.target" ]; };
      };

      # services.dunst above emits a Type=dbus unit with no [Install], which
      # leaves it "linked / ignored" and never started on a bare dwm session.
      # Give it the same session hook wallpaper-setup uses.
      dunst.Install = { WantedBy = [ "graphical-session.target" ]; };
    })
    # macOS-specific services (disable Linux systemd services)
    (lib.mkIf isDarwin (lib.mkForce { }))
  ];

  # Desktop notifications (Linux only).
  #
  # dwm has no tray, systray or notification area, and nothing on this session
  # was providing org.freedesktop.Notifications -- notify-send failed with
  # "StartServiceByName ... Timeout was reached".
  #
  # home-manager generates the unit as Type=dbus with no [Install] section,
  # expecting D-Bus to activate it on demand -- but it does not install the
  # org.freedesktop.Notifications activation file that would make that work, so
  # the unit sits "linked / ignored" and never starts. It is pulled into the
  # session explicitly below, the same way wallpaper-setup already is.
  #
  # This is what makes herdr's `[ui.toast] delivery = "system"` (see
  # users/herdr/config.toml) actually reach the screen: it is the only way a
  # blocked agent gets your attention while its herdr window sits on another tag.
  services.dunst = lib.mkIf isLinux {
    enable = true;
    settings = {
      global = {
        # dwm's bar owns the top strip; keep notifications clear of it.
        origin = "top-right";
        offset = "20x50";
        # Matches dwm's config.h font at a size that survives the 4K panel.
        font = "JetBrainsMono Nerd Font 11";
        frame_width = 2;
        corner_radius = 8;
        follow = "mouse";
        # Agent state changes arrive in bursts; keep the stack readable.
        notification_limit = 5;
        idle_threshold = 120;
      };
      # Tokyo Night, to match the herdr theme and the rest of the desktop.
      urgency_low = {
        background = "#1a1b26";
        foreground = "#a9b1d6";
        frame_color = "#414868";
        timeout = 5;
      };
      urgency_normal = {
        background = "#1a1b26";
        foreground = "#c0caf5";
        frame_color = "#7aa2f7";
        timeout = 8;
      };
      # A blocked agent should stay up until it is acknowledged.
      urgency_critical = {
        background = "#1a1b26";
        foreground = "#c0caf5";
        frame_color = "#f7768e";
        timeout = 0;
      };
    };
  };

  # Make cursor not tiny on HiDPI screens (Linux only)
  home.pointerCursor = lib.mkIf isLinux {
    enable = true;
    name = "Adwaita";
    package = pkgs.adwaita-icon-theme;
    size = 32;
    # name = "Vanilla-DMZ";
    # package = pkgs.vanilla-dmz;
    # size = 64;
    x11.enable = true;
  };

  # --- Darwin-only configuration ---

  # macOS-specific shell aliases
  home.shellAliases = lib.mkIf isDarwin {
    # Darwin rebuild shortcuts
    dm = "sudo darwin-rebuild switch --flake ~/nixos-config#macbook-cipher";
    dh = "home-manager switch --flake ~/nixos-config#macbook-cipher";

    # macOS-specific aliases
    brewup = "brew update && brew upgrade";
    finder = "open -a Finder";

    # Override Linux-specific aliases for macOS
    pbcopy = lib.mkForce "pbcopy"; # Use native macOS pbcopy
    pbpaste = lib.mkForce "pbpaste"; # Use native macOS pbpaste
  };

  # macOS-specific packages (in addition to common.nix)
  home.packages = lib.mkIf isDarwin (with pkgs; [
    # macOS-specific development tools
    rectangle # Window management

    # Neovim with nixvim configuration
    pkgs.nixvim

    # Native macOS alternatives to Linux tools
    # (common.nix handles the platform-agnostic tools)
  ]);

  # Override/disable Linux-specific configurations (only apply on Linux to avoid module evaluation on Darwin)
  programs.waybar = lib.mkIf (!isDarwin) (lib.mkForce { enable = false; });

  # Disable all Wayland/Hyprland configurations (only on Linux to avoid wayland package evaluation on Darwin)
  wayland.windowManager.hyprland =
    lib.mkIf (!isDarwin) { enable = lib.mkForce false; };

  # macOS-specific session variables
  home.sessionVariables = lib.mkIf isDarwin {
    # Override Linux-specific variables
    BROWSER = "open";

    # Remove the Linux SSH agent path override - let macOS handle it
    # SSH_AUTH_SOCK is managed by macOS launchd
  };

  # Ensure home-manager bin is in PATH before homebrew (Darwin)
  home.sessionPath = lib.mkIf isDarwin
    [ "$HOME/.local/state/nix/profiles/home-manager/home-path/bin" ];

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

  # Email configuration - DISABLED to prevent GPG password prompts
  # # Email configuration - mbsync for Gmail IMAP
  # home.file.".mbsyncrc".text = ''
  #   # Gmail IMAP configuration
  #   IMAPAccount gmail
  #   Host imap.gmail.com
  #   User jon@join.build
  #   PassCmd "pass email/gmail/app-password"
  #   SSLType IMAPS
  #   CertificateFile /etc/ssl/certs/ca-certificates.crt
  #
  #   IMAPStore gmail-remote
  #   Account gmail
  #
  #   MaildirStore gmail-local
  #   Path ~/mail/
  #   Inbox ~/mail/Inbox
  #   SubFolders Verbatim
  #
  #   Channel gmail
  #   Far :gmail-remote:
  #   Near :gmail-local:
  #   Patterns * ![Gmail]* "[Gmail]/Sent Mail" "[Gmail]/Starred" "[Gmail]/All Mail" "[Gmail]/Drafts" "[Gmail]/Trash"
  #   Create Both
  #   Expunge Both
  #   SyncState *
  # '';

  # # Email configuration - msmtp for SMTP
  # home.file.".msmtprc".text = ''
  #   defaults
  #   auth on
  #   tls on
  #   tls_trust_file /etc/ssl/certs/ca-certificates.crt
  #   logfile ~/.msmtp.log
  #
  #   account gmail
  #   host smtp.gmail.com
  #   port 587
  #   from jon@join.build
  #   user jon@join.build
  #   passwordeval "pass email/gmail/app-password"
  #
  #   account default : gmail
  # '';
  #
  # # Set permissions for msmtprc (msmtp requires 0600)
  # home.activation.msmtpPermissions = lib.hm.dag.entryAfter ["writeBoundary"] ''
  #   chmod 0600 ~/.msmtprc || true
  # '';

  # # Systemd service for mbsync
  # systemd.user.services.mbsync = {
  #   Unit = {
  #     Description = "mbsync synchronization";
  #     After = [ "network-online.target" ];
  #   };
  #   Service = {
  #     Type = "oneshot";
  #     ExecStart = "${pkgs.isync}/bin/mbsync -a";
  #     StandardOutput = "journal";
  #     StandardError = "journal";
  #   };
  # };

  # # Systemd timer for mbsync
  # systemd.user.timers.mbsync = {
  #   Unit = {
  #     Description = "mbsync timer";
  #   };
  #   Timer = {
  #     OnBootSec = "2m";
  #     OnUnitActiveSec = "5m";
  #     Unit = "mbsync.service";
  #   };
  #   Install = {
  #     WantedBy = [ "timers.target" ];
  #   };
  # };
}
