{
  callPackage ? pkgs.callPackage,
  stdenv ? pkgs.stdenv,
  pkgs ? import <nixpkgs> { },
}:

let
  # One zip per platform, from the release's terraform_<version>_SHA256SUMS.
  # Update all four together with the version.
  hashes = {
    aarch64-linux = "sha256-fZuKuBeQdxtchywGqJgrwltmlxko3MskT+CkHiRRdwo=";
    x86_64-linux = "sha256-3NSzEiXdlgQE90QxXAw4I6fe7aQ7ygJWoX/HYgktfhs=";
    aarch64-darwin = "sha256-8uUnZqWPHiboMgC0tOX+gTyCd4bSD6eqAdm8wemRiyY=";
    x86_64-darwin = "sha256-4Icf9tikd+0H/bWkpMpDJTJeNclbSTDnzN6uJC26iX0=";
  };
in
callPackage (import ./hashicorp/generic.nix) {
  name = "terraform";
  version = "1.15.0";
  sha256 = hashes.${stdenv.hostPlatform.system};
}
