# Custom DWM build from github.com/JonnyWalker81/dwm (xmonad-parity branch)
# This overrides the nixpkgs dwm package so that
# services.xserver.windowManager.dwm.enable uses our patched version.
#
# After pushing changes to the DWM repo, update the rev and hash below,
# then rebuild NixOS.
final: prev: {
  dwm = prev.dwm.overrideAttrs (old: {
    src = prev.fetchFromGitHub {
      owner = "JonnyWalker81";
      repo = "dwm";
      rev = "f40f30a7b2366c4b7ff45f91f8ec1f5b4c4a4806";
      sha256 = "sha256-Rvhif292Zlj6s0kc1Nf1cgrIuHkwDkl8QMUy7jl6s9g=";
    };

    # config.mk uses pkg-config for NixOS compatibility
    nativeBuildInputs = (old.nativeBuildInputs or [ ]) ++ [ prev.pkg-config ];

    buildInputs = (old.buildInputs or [ ]) ++ [
      prev.xorg.libX11
      prev.xorg.libXft
      prev.xorg.libXinerama
      prev.freetype
      prev.fontconfig
    ];
  });
}
