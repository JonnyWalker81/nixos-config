{
  description = "NixOS configuration and Home Manager configuration";

  inputs = {
    nixpkgs.url = "github:nixos/nixpkgs/nixos-26.11";
    nixpkgs-unstable.url = "github:nixos/nixpkgs/nixos-unstable";

    darwin.url = "github:lnl7/nix-darwin/master";
    darwin.inputs.nixpkgs.follows = "nixpkgs-unstable";
    home-manager.url = "github:nix-community/home-manager/release-26.11";
    home-manager.inputs.nixpkgs.follows = "nixpkgs";

    # nix-darwin follows nixpkgs-unstable, so Darwin systems evaluate against
    # unstable pkgs. Stable home-manager release modules against that pkgs set
    # emit deprecation warnings and risk real breakage, so Darwin gets the
    # matching home-manager master branch instead.
    home-manager-unstable.url = "github:nix-community/home-manager";
    home-manager-unstable.inputs.nixpkgs.follows = "nixpkgs-unstable";
    # Locks nixpkgs to an older version with an older Kernel that boots
    # on VMware Fusion Tech Preview. This can be swapped to nixpkgs when
    # the TP fixes the bug.
    nixpkgs-old-kernel.url = "github:nixos/nixpkgs/bacbfd713b4781a4a82c1f390f8fe21ae3b8b95b";
    emacs-overlay.url = "github:nix-community/emacs-overlay";

    # Pinned to v1.1.3: the last release whose OpenGL renderer needs only GL 3.3.
    # 1.2.0+ requires GL 4.3 with SSBOs, which the Parallels virgl path (GL 4.0,
    # zero SSBOs) can't provide, forcing CPU-only llvmpipe rendering.
    ghostty = {
      url = "github:ghostty-org/ghostty/v1.1.3";
    };

    hyprland.url = "github:hyprwm/Hyprland?ref=v0.50.1";

    nixvim = {
      url = "github:JonnyWalker81/cipher-nixvim";
      inputs.nixpkgs.follows = "nixpkgs-unstable";
      # The nightly neovim must be built from the same nixpkgs as its lua
      # plugins. Left on the overlay's own pin, the two drift apart on any
      # stdenv rebuild and buildEnv fails on two conflicting luajit paths.
      inputs.neovim-nightly-overlay.inputs.nixpkgs.follows = "nixpkgs-unstable";
    };

    # DankMono font
    dankmono.url = "github:JonnyWalker81/dankmono-font";
    dankmono.inputs.nixpkgs.follows = "nixpkgs";

    claude-code.url = "github:sadjow/claude-code-nix";

    # query-crafter: own SQL TUI (binaries: query-crafter, qc)
    query-crafter.url = "github:JonnyWalker81/query-crafter";

    # rex-mail: own email client that runs as a block in Rex (binaries:
    # rex-mail, rex-mailctl). Upgrade with `nix flake update rex-mail`.
    rex-mail = {
      url = "github:JonnyWalker81/rex-mail";
      inputs.nixpkgs.follows = "nixpkgs-unstable";
    };

    # rex-scout: own picker that finds any Rex pane by number, title or text.
    # Upgrade with `nix flake update rex-scout`.
    rex-scout = {
      url = "github:JonnyWalker81/rex-scout";
      inputs.nixpkgs.follows = "nixpkgs-unstable";
    };

    # neorex: Rex-native Neovim frontend, built from source with Zig. Follows
    # unstable, the channel upstream builds against, instead of pulling in a
    # third nixpkgs.
    neorex = {
      url = "github:alexrlocke/neorex";
      inputs.nixpkgs.follows = "nixpkgs-unstable";
    };

    # leaf: document viewer for PDFs, Markdown, Office files and more. Pinned to
    # a release: main opens its views as Rex blocks, tested only on newer Rex
    # servers. To upgrade, change the tag.
    leaf = {
      url = "github:DeepanshuMishraa/leaf/v0.22.4";
      inputs.nixpkgs.follows = "nixpkgs-unstable";
    };

    # Rex server for cipher: the prebuilt release binary, on the preview channel
    # to match the Mac app. Upgrade with `nix flake update rex`.
    rex = {
      url = "https://pkgs.superlogical.com/rex/nix/preview.tar.gz";
      inputs.nixpkgs.follows = "nixpkgs";
    };

    # disko: disk layout for contabo, applied when it is installed
    disko.url = "github:nix-community/disko/latest";
    disko.inputs.nixpkgs.follows = "nixpkgs";

    # nix-homebrew for managing Homebrew on macOS
    nix-homebrew.url = "github:zhaofengli-wip/nix-homebrew";
    homebrew-core = {
      url = "github:homebrew/homebrew-core";
      flake = false;
    };
    homebrew-cask = {
      url = "github:homebrew/homebrew-cask";
      flake = false;
    };
  };

  outputs =
    {
      self,
      darwin,
      ghostty,
      nixpkgs,
      nixpkgs-unstable,
      home-manager,
      nix-homebrew,
      homebrew-core,
      homebrew-cask,
      ...
    }@inputs:
    let
      # Overlays applied to all system configurations.
      # Split into three groups:
      #   1. External flake overlays (from flake inputs directly)
      #   2. Input-dependent overlays (our files that need flake inputs)
      #   3. Auto-discovered overlays (plain final: prev: files in overlays/)
      overlays = [
        # --- External flake overlays ---
        inputs.emacs-overlay.overlay
        inputs.claude-code.overlays.default

        # --- Input-dependent overlays (must be explicitly imported) ---
        (import ./overlays/unstable-packages.nix { inherit inputs; })
        (import ./overlays/fonts.nix { inherit inputs; })
        (import ./overlays/nixvim.nix { inherit inputs; })

        # --- Auto-discovered overlays (no inputs needed) ---
        (import ./overlays/default.nix)
        (import ./overlays/dwm.nix)
        (import ./overlays/emacs.nix)
        (import ./overlays/firefox-hidpi.nix)
        (import ./overlays/picom.nix)
        (import ./overlays/tree-sitter.nix)
        (import ./overlays/vim-plugins.nix)
      ];

      # Single unified builder for all system configurations (NixOS, Darwin, WSL).
      mkSystem = import ./lib/mksystem.nix { inherit overlays nixpkgs inputs; };
    in
    {

      nixosConfigurations.vm-aarch64-prl = mkSystem "vm-aarch64-prl" {
        system = "aarch64-linux";
        user = "cipher";
      };

      nixosConfigurations.vm-aarch64 = mkSystem "vm-aarch64" {
        nixpkgsOverride = inputs.nixpkgs-old-kernel;
        system = "aarch64-linux";
        user = "cipher";
      };

      nixosConfigurations.vm-intel = mkSystem "vm-intel" {
        system = "x86_64-linux";
        user = "jrothberg";
      };

      nixosConfigurations.contabo = mkSystem "contabo" {
        system = "x86_64-linux";
        user = "memento";
        extraModules = [ inputs.disko.nixosModules.disko ];
      };

      darwinConfigurations.vm-darwin = mkSystem "vm-darwin" {
        system = "x86_64-darwin";
        user = "jrothberg";
        darwin = true;
        extraModules = [ inputs.nix-homebrew.darwinModules.nix-homebrew ];
      };

      darwinConfigurations.macbook-phantom = mkSystem "macbook-phantom" {
        system = "aarch64-darwin";
        user = "phantom";
        darwin = true;
        extraModules = [ inputs.nix-homebrew.darwinModules.nix-homebrew ];
      };

      darwinConfigurations.macbook-cipher = mkSystem "macbook-cipher" {
        system = "aarch64-darwin";
        user = "cipher";
        darwin = true;
        extraModules = [ inputs.nix-homebrew.darwinModules.nix-homebrew ];
      };

    };
}
