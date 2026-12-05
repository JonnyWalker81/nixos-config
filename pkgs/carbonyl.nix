{ lib
, stdenv
, fetchurl
, unzip
, makeWrapper
, autoPatchelfHook ? null
, # Linux runtime deps for Chromium/Carbonyl (direct NEEDED + common dlopens).
  nss ? null
, nspr ? null
, expat ? null
, alsa-lib ? null
}:

let
  version = "0.0.3";

  # One zip per platform. Hashes come from `nix-prefetch-url` on the GitHub
  # release artifacts; see the carbonyl repo for provenance.
  srcs = {
    aarch64-linux = fetchurl {
      url = "https://github.com/fathyb/carbonyl/releases/download/v${version}/carbonyl.linux-arm64.zip";
      sha256 = "1glp26dcarzqzpn4wvpif52vvq6w9acn0b2yjdaf9ayd728wjxav";
    };
    x86_64-linux = fetchurl {
      url = "https://github.com/fathyb/carbonyl/releases/download/v${version}/carbonyl.linux-amd64.zip";
      sha256 = "1lksxjhsdbiyz66jnhhhm12j7f856x143qsfzdrzfcmv57m05aa6";
    };
    aarch64-darwin = fetchurl {
      url = "https://github.com/fathyb/carbonyl/releases/download/v${version}/carbonyl.macos-arm64.zip";
      sha256 = "0r40v6pfmya1ppqk11abz33r9l6q6nzyw04xzyl99snqcir1kycc";
    };
    x86_64-darwin = fetchurl {
      url = "https://github.com/fathyb/carbonyl/releases/download/v${version}/carbonyl.macos-amd64.zip";
      sha256 = "18r9f0yv6wdc6n2qgh4ivv4k3pn7fwwcsw50i0cxwr234l37aw99";
    };
  };

  system = stdenv.hostPlatform.system;
  src = srcs.${system} or (throw "carbonyl: unsupported system ${system}");
in
stdenv.mkDerivation {
  pname = "carbonyl";
  inherit version src;

  # The zip expands to carbonyl-${version}/, treat that as sourceRoot.
  sourceRoot = "carbonyl-${version}";

  nativeBuildInputs = [ unzip makeWrapper ]
    ++ lib.optional stdenv.hostPlatform.isLinux autoPatchelfHook;

  # Only NEEDED libs the binary links against directly; sibling .so files
  # resolve via the zip's RPATH=$ORIGIN/.
  buildInputs = lib.optionals stdenv.hostPlatform.isLinux [
    nss
    nspr
    expat
    alsa-lib
    stdenv.cc.cc.lib
  ];

  dontStrip = true;

  installPhase = ''
    runHook preInstall
    mkdir -p "$out/libexec/carbonyl" "$out/bin"
    cp -R . "$out/libexec/carbonyl/"
    makeWrapper "$out/libexec/carbonyl/carbonyl" "$out/bin/carbonyl"
    runHook postInstall
  '';

  meta = with lib; {
    description = "Chromium-based web browser that runs in a terminal (prebuilt upstream binary)";
    homepage = "https://github.com/fathyb/carbonyl";
    license = licenses.bsd3;
    platforms = builtins.attrNames srcs;
    sourceProvenance = with sourceTypes; [ binaryNativeCode ];
    mainProgram = "carbonyl";
    maintainers = [ ];
  };
}
