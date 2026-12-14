{
  isWSL,
  isDarwin,
  inputs,
  ...
}:

{
  config,
  lib,
  pkgs,
  ...
}:
let
  isLinux = !isDarwin;

  # Darwin runs home-manager master, which folded git's standalone options into
  # programs.git.settings; NixOS is still on release-25.05. See users/common/git.nix.
  hmNew = lib.versionAtLeast config.home.version.release "26.05";

  common = import ../common {
    inherit
      config
      lib
      pkgs
      isWSL
      inputs
      ;
    system = pkgs.stdenv.hostPlatform.system;
  };
in
{
  imports = [ common ];

  programs.chromium = lib.mkIf isLinux {
    enable = true;
    package = pkgs.google-chrome;
  };

  programs.git = if hmNew then {
    settings.user.email = "jrothberg@bluebeam.com";
  } else {
    userEmail = "jrothberg@bluebeam.com";
  };

  # --- Linux-only configuration ---

  home.file = lib.mkIf isLinux {
    ".config/rofi/config.rasi".text = ''
      // Write your configuration

      // String interpolation to get the store path
      @theme "${pkgs.rofi-unwrapped}/share/rofi/themes/glue_pro_blue.rasi"
    '';

    ".config/greenclip.toml" = {
      source = ../greenclip/greenclip.toml;
    };

    ".config/clipcat/clipcatd.toml" = {
      source = ../clipcat/clipcatd.toml;
    };

    ".config/clipcat/clipcatctl.toml" = {
      source = ../clipcat/clipcatctl.toml;
    };

    ".config/clipcat/clipcat-menu.toml" = {
      source = ../clipcat/clipcat-menu.toml;
    };

    # home.file.".config/picom/picom.conf" = { source = ../picom/picom.conf; };

    ".xmonad/xmonad.hs" = {
      source = ../xmonad/xmonad.hs;
    };

    ".config/xmobar/.xmobarrc" = {
      source = ../xmobar/.xmobarrc;
    };

    # DWM autostart and status bar scripts
    ".local/share/dwm/autostart.sh" = {
      source = ../dwm/autostart.sh;
      executable = true;
    };

    ".local/share/dwm/dwm-statusbar.sh" = {
      source = ../dwm/dwm-statusbar.sh;
      executable = true;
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

  # Email configuration - DISABLED to prevent GPG password prompts
  # # Email configuration - mbsync for Gmail IMAP
  # home.file.".mbsyncrc".text = ''
  #   # Gmail IMAP configuration
  #   IMAPAccount gmail
  #   Host imap.gmail.com
  #   User jrothberg@bluebeam.com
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
  # home.file.".msmtprc" = {
  #   text = ''
  #     defaults
  #     auth on
  #     tls on
  #     tls_trust_file /etc/ssl/certs/ca-certificates.crt
  #     logfile ~/.msmtp.log
  #
  #     account gmail
  #     host smtp.gmail.com
  #     port 587
  #     from jrothberg@bluebeam.com
  #     user jrothberg@bluebeam.com
  #     passwordeval "pass email/gmail/app-password"
  #
  #     account default : gmail
  #   '';
  #   mode = "0600"; # Secure permissions
  # };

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
