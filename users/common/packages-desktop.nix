# Packages that need a screen: fonts, graphical apps and window-manager tools.
# Left out on headless machines (see `headless` in default.nix).
{
  lib,
  pkgs,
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
    pkgs.monaspace
    pkgs.fira-code
    pkgs.fira-code-symbols
  ]
  ++ lib.optionals (!pkgs.stdenv.hostPlatform.isDarwin) [
    pkgs.pgmanage
    pkgs.pgadmin4
    pkgs.libreoffice
    pkgs.chromium
    pkgs.feh
    pkgs.kitty
    pkgs.font-awesome_5
    pkgs.powerline-fonts
    pkgs.powerline-symbols
    pkgs.lapce
    pkgs.acpi
    pkgs.pcmanfm
    pkgs.nemo
    pkgs.rofi
    pkgs.vscode
    pkgs.haskellPackages.libmpd
    pkgs.haskellPackages.xmobar
    pkgs.nyxt
    pkgs.wezterm
    pkgs.ghostty # Now using nixpkgs version which supports macOS
    pkgs.gtk3
    pkgs.warp-terminal
    pkgs.google-chrome # official arm64 Linux build (unfree)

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
  ];
}
