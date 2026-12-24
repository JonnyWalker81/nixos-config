# cipher's setup without the desktop, for the contabo server.
{ isWSL, isDarwin, inputs, ... }:

{ config, lib, pkgs, ... }:
let
  common = import ../common {
    inherit config lib pkgs isWSL inputs;
    system = pkgs.stdenv.hostPlatform.system;
    headless = true;
  };
in {
  imports = [
    common
    ../common/ticket.nix
    inputs.rex.homeManagerModules.default
  ];

  # Personal Rex server on the machine's own Tailscale address, so other devices
  # reach it as `contabo`. Only the tailnet owner's devices are let in. The
  # module's tailscale.enable is not used: it adds a second device to the
  # tailnet, and cipher already has the default name, `rex`. A switch never
  # restarts the server, because that ends every session: run
  # `systemctl --user restart rex` to move to a new version.
  services.rex = {
    enable = true;
    extraListen = [ "tailnet://:7297" ];
  };

  programs.git.settings.user.email = "jon@join.build";

  # Rebuild this machine from ~/nixos-config, like rp and ri for the VMs.
  programs.zsh.shellAliases.rc = "sudo nixos-rebuild switch --flake .#contabo";

  # herdr (terminal workspace manager for AI coding agents)
  home.file.".config/herdr/config.toml".source = ../herdr/config.toml;

  programs.go = {
    enable = true;
    package =
      inputs.nixpkgs-unstable.legacyPackages.${pkgs.stdenv.hostPlatform.system}.go;
  };
}
