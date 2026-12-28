{ pkgs, inputs, currentSystem, ... }:

{
  # User configuration for phantom on macOS
  users.users.phantom = {
    home = "/Users/phantom";
    shell = pkgs.zsh;
  };

  # nix-homebrew declarative tap management
  nix-homebrew = {
    enable = true;
    enableRosetta = currentSystem == "aarch64-darwin";
    user = "phantom";
    taps = {
      "homebrew/homebrew-core" = inputs.homebrew-core;
      "homebrew/homebrew-cask" = inputs.homebrew-cask;
    };
    mutableTaps = false;
  };

  # Enable zsh system-wide
  programs.zsh.enable = true;

  # skhd: global app hotkeys (Ctrl+Cmd+R Rex, +B Helium, ...). Needs
  # Accessibility permission for the skhd binary.
  services.skhd = {
    enable = true;
    skhdConfig = builtins.readFile ../skhd/skhdrc;
  };

  # macOS-specific system settings
  system = {
    # Required for nix-darwin
    stateVersion = 6;

    # Set the primary user for system defaults
    primaryUser = "phantom";

    # Set macOS system preferences
    defaults = {
      # Dock settings
      dock = {
        autohide = false;
        show-recents = false;
        launchanim = true;
        mouse-over-hilite-stack = true;
        orientation = "bottom";
        tilesize = 48;
        # dinky numbers workspaces by Space order; keep macOS from reshuffling them.
        mru-spaces = false;
      };

      # Finder settings
      finder = {
        AppleShowAllExtensions = true;
        QuitMenuItem = true;
        FXEnableExtensionChangeWarning = false;
      };

      # Global system settings
      NSGlobalDomain = {
        AppleShowAllExtensions = true;
        ApplePressAndHoldEnabled = false;

        # Key repeat settings (faster)
        KeyRepeat = 1;
        InitialKeyRepeat = 10;

        # Mouse and trackpad
        "com.apple.mouse.tapBehavior" = 1;
        "com.apple.trackpad.enableSecondaryClick" = true;
      };

      # dinky ships Sparkle, but the app lives in the read-only Nix store:
      # updates come from bumping pkgs/dinky.nix, not from the app itself.
      CustomUserPreferences = {
        "com.brnbw.dinky" = {
          SUEnableAutomaticChecks = false;
          SUAutomaticallyUpdate = false;
        };
        # Off so Cmd-Tab / Dock clicks use dinky's fast Space switch
        # ("When switching to an application, switch to a Space with open windows").
        NSGlobalDomain.AppleSpacesSwitchOnActivate = false;
      };
    };

    # Keyboard settings
    keyboard = {
      enableKeyMapping = true;
      remapCapsLockToEscape = true;
    };
  };

  # Disable nix-darwin's Nix management for Determinate Systems compatibility
  nix.enable = false;

  # Allow unfree packages
  nixpkgs.config.allowUnfree = true;
  nixpkgs.config.allowUnsupportedSystem = true;
  nixpkgs.config.input-fonts.acceptLicense = true;

  # Import overlays (handled by mkvm-darwin.nix at the flake level)
  # nixpkgs.overlays = import ../../lib/overlays.nix;

  # System packages that should be available and linked to /Applications
  environment.systemPackages = with pkgs; [
    # Add Emacs to system packages so it appears in /Applications/Nix Apps
    (if stdenv.hostPlatform.isDarwin then emacs-unstable else emacs)
    # Add Ghostty to system packages so it appears in /Applications/Nix Apps
    ghostty
    # Carbonyl: Chromium-based web browser that runs in a terminal.
    carbonyl
    # dinky (pkgs/dinky.nix, users/dinky/dinky.toml) is off in favour of
    # Spaceman (the anomaly-spaceman cask below); add `dinky` back here and
    # its config in home-manager.nix to switch back. Never run both.
  ];

  # Fonts configuration for macOS
  fonts = {
    packages = with pkgs; [
      jetbrains-mono
      monaspace
      fira-code
      fira-code-symbols
      # (nerdfonts.override { fonts = [ "JetBrainsMono" ]; })
    ];
  };

  # Homebrew configuration (managed by nix-homebrew)
  homebrew = {
    enable = true;
    onActivation = {
      autoUpdate = true;
      cleanup = "zap"; # Remove unlisted packages
    };
    # Taps managed by nix-homebrew - list here to prevent cleanup from untapping
    taps = [ "homebrew/homebrew-core" "homebrew/homebrew-cask" ];
    brews = [
      # CLI tools managed by Homebrew
      # Example: "wget"
    ];
    casks = [
      # Spaceman tiling window manager (config: users/spaceman/config.toml).
      # Not plain "spaceman": that cask is an unrelated Spaces menu bar app.
      # The cask is auto_updates, so the app updates itself from here on.
      "anomaly-spaceman"
      # Raycast: launcher; its Switch Windows command is the app picker.
      "raycast"
    ];
  };
}
