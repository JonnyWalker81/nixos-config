# Packages pulled from unstable nixpkgs and ghostty platform-conditional build
# This overlay requires flake inputs, so it must be explicitly imported.
{ inputs }:

final: prev:
let
  unstablePkgs = import inputs.nixpkgs-unstable {
    system = prev.stdenv.hostPlatform.system;
    config.allowUnfree = true;
  };
in {
  # Expose the full unstable package set for downstream use
  unstable = unstablePkgs;

  # Specific packages from unstable
  kitty = unstablePkgs.kitty;
  xmobar = unstablePkgs.xmobar;
  awscli2 = unstablePkgs.awscli2;

  # herdr: terminal workspace manager for AI coding agents (not in stable 25.05)
  herdr = unstablePkgs.herdr;

  # Stable 25.05 still ships the legacy TypeScript codex (0.1.x); use unstable
  # for the current Rust rewrite.
  codex = unstablePkgs.codex;

  # opencode from unstable rather than the upstream flake: the flake's
  # node_modules derivation runs `bun install --frozen-lockfile` against the live
  # npm registry, which now fails for any pinned tag once resolution drifts.
  # Wrap prettier onto PATH so opencode's built-in formatter resolves at runtime.
  opencode = prev.symlinkJoin {
    name = "opencode-${unstablePkgs.opencode.version}";
    paths = [ unstablePkgs.opencode ];
    nativeBuildInputs = [ prev.makeWrapper ];
    postBuild = ''
      wrapProgram $out/bin/opencode \
        --prefix PATH : ${prev.lib.makeBinPath [ unstablePkgs.prettier ]}
    '';
    inherit (unstablePkgs.opencode) meta;
  };

  # Use the flake overlay for Linux (optimized build), ghostty-bin from unstable for macOS
  #
  # The Linux build runs on the GPU via Mesa's virgl driver over Parallels'
  # virtio-gpu, which advertises only GL 4.0 with zero SSBOs. Ghostty 1.2.0+
  # needs GL 4.3 + SSBOs and silently fails surface init (error.OpenGLOutdated,
  # exit 0, no window) on that context, so the ghostty input is pinned to
  # v1.1.3 (GL 3.3, no SSBOs) in flake.nix. Do not unpin it without moving
  # back to llvmpipe (LIBGL_ALWAYS_SOFTWARE=1), which costs several cores.
  ghostty = if prev.stdenv.hostPlatform.isLinux then
    inputs.ghostty.packages.${prev.stdenv.hostPlatform.system}.default
  else
    unstablePkgs.ghostty-bin;
}
