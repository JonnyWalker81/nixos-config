{ lib
, stdenvNoCC
, fetchurl
, unzip
, makeWrapper
}:

# dinky: tiling window manager for macOS that leaves SIP on (https://dinky.rodeo).
#
# Repackages the upstream notarized release zip untouched. The app is signed
# with a Developer ID (team DDB8SQMXS9, bundle com.brnbw.dinky), so macOS keys
# the Accessibility grant to that signature rather than the store path: bumping
# the version does not reset the permission. `dontFixup` keeps stdenv from
# rewriting anything inside the bundle, which would break the signature.
#
# To update: bump `version`, then set `hash` to the sha256 digest GitHub lists
# for dinky.app.zip on the release page (convert with `nix hash convert`).
stdenvNoCC.mkDerivation rec {
  pname = "dinky";
  version = "0.31";

  src = fetchurl {
    url = "https://github.com/mikker/Dinky/releases/download/v${version}/dinky.app.zip";
    hash = "sha256-DBFOp6KEJSatqz/f2DP5qjUhLh92q061lgriPNSsD2E=";
  };

  nativeBuildInputs = [ unzip makeWrapper ];

  # The zip holds dinky.app plus a __MACOSX resource-fork folder.
  sourceRoot = ".";

  dontConfigure = true;
  dontBuild = true;
  dontFixup = true;

  installPhase = ''
    runHook preInstall
    mkdir -p $out/Applications $out/bin
    cp -R dinky.app $out/Applications/
    # The app binary doubles as the CLI (`dinky workspace 3`, `dinky doctor`).
    makeWrapper $out/Applications/dinky.app/Contents/MacOS/dinky $out/bin/dinky
    runHook postInstall
  '';

  meta = {
    description = "Tiling window manager for macOS on native Spaces, with SIP left on";
    homepage = "https://dinky.rodeo";
    license = lib.licenses.mit;
    platforms = lib.platforms.darwin;
    sourceProvenance = [ lib.sourceTypes.binaryNativeCode ];
    mainProgram = "dinky";
  };
}
