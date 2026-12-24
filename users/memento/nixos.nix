{ pkgs, ... }:

{
  programs.zsh.enable = true;

  # No password: log in with the SSH key. sudo asks for none (linux-base.nix).
  users.users.memento = {
    isNormalUser = true;
    # users/common/shell.nix and services.nix expect /run/user/1000.
    uid = 1000;
    extraGroups = [ "docker" "wheel" ];
    shell = pkgs.zsh;
    openssh.authorizedKeys.keys = [
      "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIJL6Jv30cOJ6Nqu0/pGXnxF+1pRR3qPahDKFxzJfn7Mr"
    ];
  };
}
