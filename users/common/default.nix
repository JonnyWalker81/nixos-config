# headless: leave out everything that needs a screen. Set by servers.
{ config, lib, pkgs, system, inputs, headless ? false, ... }:

{
  home.stateVersion = "25.05";
  home.enableNixpkgsReleaseCheck = false; # Disable version mismatch warning
  xdg.enable = true;

  # Pass inputs to sub-modules that need it (e.g., packages.nix for nixvim)
  _module.args.inputs = inputs;
  _module.args.headless = headless;

  imports = [
    ./packages.nix
    ./shell.nix
    ./git.nix
    ./editors.nix
    ./services.nix
    ./dotfiles.nix
  ] ++ lib.optionals (!headless) [
    ./packages-desktop.nix
    ./terminal.nix
    ./desktop.nix
  ];
}
