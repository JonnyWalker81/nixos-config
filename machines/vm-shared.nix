{
  config,
  pkgs,
  lib,
  currentSystem,
  currentSystemName,
  currentSystemUser,
  inputs,
  ...
}:

{
  imports = [ ./linux-base.nix ../modules/desktop ];
  boot.kernelPackages = pkgs.linuxPackages_6_6;
  # We expect to run the VM on hidpi machines.
  hardware.graphics = {
    enable = true;

    # For VM environments, ensure software rendering fallback
    extraPackages = with pkgs; [
      mesa
      libvdpau-va-gl
      libva-vdpau-driver
    ];
  };

  # Use the systemd-boot EFI boot loader.
  boot.loader.systemd-boot.enable = true;
  boot.loader.systemd-boot.configurationLimit = 20;
  boot.loader.efi.canTouchEfiVariables = true;

  nixpkgs.config.allowUnsupportedSystem = true;
  nixpkgs.config.input-fonts.acceptLicense = true;

  boot.loader.systemd-boot.consoleMode = "0";

  # Define your hostname.
  networking.hostName = "cipher";

  i18n = {
    defaultLocale = "en_US.UTF-8";
    inputMethod = {
      type = "fcitx5";
      enable = true;
      fcitx5.addons = with pkgs; [
        fcitx5-mozc
        fcitx5-gtk
        qt6Packages.fcitx5-chinese-addons
      ];
    };
  };

  # Window manager toggles -- set to true/false to control which WMs are built.
  # All four enabled for backward compatibility; disable unused ones to speed up rebuilds.
  desktop.xmonad.enable = true;
  desktop.dwm.enable = true;
  desktop.awesome.enable = true;
  desktop.hyprland.enable = true;

  # setup windowing environment
  services = {
    displayManager = {
      defaultSession = "none+dwm";
      sddm = {
        enable = true;
        wayland.enable = true;
        theme = "breeze";
      };
    };

    xserver = {
      enable = true;
      xkb.layout = "us";
      dpi = 220;

      desktopManager = {
        xterm.enable = false;
        wallpaper.mode = "fill";
      };

      displayManager = {
        sessionCommands = ''
          ${pkgs.xset}/bin/xset r rate 300 60 || true
        '';
      };
    };
  };

  # SDDM must never place the graphical session on a VT that has a getty.
  #
  # sddm 0.21 picks the VT for the X11 *user* session at login time with a bare
  # ioctl(/dev/tty0, VT_OPENQRY) and applies no lower bound. The
  # `[X11] MinimumVT = 7` that the nixpkgs sddm module writes into
  # /etc/sddm.conf is dead code -- the option no longer exists upstream, and the
  # string is absent from the entire sddm package. nixpkgs still assumes it
  # works: it sets services.xserver.tty = null ("allow sddm to allocate TTYs
  # dynamically") and then hard-codes only `Conflicts = [ "getty@tty7.service" ]`
  # on display-manager.service. The greeter does land on VT 7; the session does
  # not.
  #
  # So whenever VT_OPENQRY hands out VT 1, the session lands on top of
  # getty@tty1.service (Type=idle, TTYVHangup=yes, TTYReset=yes,
  # TTYVTDisallocate=yes). Five seconds after boot -- systemd's Type=idle
  # deadline -- the hangup on /dev/tty1 SIGHUPs the whole session: the xsession
  # script and dwm die silently (dwm installs only a SIGCHLD handler, so SIGHUP
  # takes its default action: no message, no core) and Xorg, which catches
  # SIGHUP and which sddm runs with `-noreset` appended after our `-terminate`,
  # RESETS instead of exiting and comes back as a live but clientless server
  # still holding VT 1 in graphics mode. That is the black screen, and it is
  # permanent: sddm's helper exits 1 and never re-adds a display.
  #
  # Measured on this machine: every tty1 session in wtmp has died inside one
  # second (10 of them, since Feb 2026); every tty2+ session has lived for
  # weeks (14, 17, 25, 45, 77 days). The retry-and-get-tty2 reflex is what hid
  # this for months.
  #
  # Masking the tty1 getty removes both halves at once: the hangup agent, and
  # the only VT_DISALLOCATE caller that can make VT 1 look free to VT_OPENQRY.
  # Both units are required and neither is redundant --
  # getty.target.wants/autovt@tty1.service is the symlink that pulls it in at
  # boot, and getty@tty1.service is the canonical id logind starts on demand
  # (systemctl show autovt@tty1.service -> Id=getty@tty1.service). Ctrl+Alt+F2
  # through F6 still spawn on-demand consoles via autovt@, so the text-login
  # escape hatch is unaffected -- in fact it is restored, since it used to be
  # invisible underneath the X server on the same VT.
  systemd.services."getty@tty1".enable = false;
  systemd.services."autovt@tty1".enable = false;

  # Manage fonts. We pull these from a secret directory since most of these
  # fonts require a purchase.
  fonts = {
    fontDir.enable = true;

    packages =
      with pkgs;
      [
        fira-code
        fira-code-symbols
        jetbrains-mono
      ]
      ++ builtins.filter lib.attrsets.isDerivation (builtins.attrValues pkgs.nerd-fonts);
  };

  # List packages installed in system profile. To search, run:
  # $ nix search wget
  environment.systemPackages =
    with pkgs;
    [
      rxvt-unicode-unwrapped
      dmenu
      picom-pijulius

      (writeShellScriptBin "xrandr-auto" ''
        # Use the new display profile system for auto-detection
        ${../scripts/display-profiles/display-switcher.sh} auto
      '')
    ]
    ++ lib.optionals (currentSystemName == "vm-aarch64") [

      # This is needed for the vmware user tools clipboard to work.
      # You can test if you don't need this by deleting this and seeing
      # if the clipboard sill works.
      gtkmm3

      # VMware on M1 doesn't support automatic resizing yet and on
      # my big monitor it doesn't detect the resolution either so we just
      # manualy create the resolution and switch to it with this script.
      # This script could be better but its hopefully temporary so just force it.
    ];

  environment.sessionVariables = { };

  services.openssh.settings.PasswordAuthentication = true;

  # Disable the firewall since we're in a VM and we want to make it
  # easy to visit stuff in here. We only use NAT networking anyways.
  networking.firewall.enable = false;

  # This value determines the NixOS release from which the default
  # settings for stateful data, like file locations and database versions
  # on your system were taken. It‘s perfectly fine and recommended to leave
  # this value at the release version of the first install of this system.
  # Before changing this value read the documentation for this option
  # (e.g. man configuration.nix or on https://nixos.org/nixos/options.html).
  system.stateVersion = "22.11"; # Did you read the comment?
}
