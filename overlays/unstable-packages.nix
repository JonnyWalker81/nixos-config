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
  # The Linux build is wrapped to force llvmpipe. Ghostty's OpenGL renderer
  # requires GL 4.3, but this VM's 3D path is Mesa's virgl driver
  # (virtio_gpu_dri.so) over Parallels' virtio-gpu, which only advertises GL
  # 4.0. On that context ghostty logs "OpenGL version is too old", fails
  # surface init with error.OpenGLOutdated and exits 0 -- the window never
  # appears, so every launcher (dwm Mod+Shift+Return, hyprland, xmonad,
  # awesome, waybar, sxhkd) looks like it starts the app and immediately loses
  # it. llvmpipe advertises GL 4.5 and initializes cleanly.
  #
  # Wrapping the package rather than each keybind keeps the single call site,
  # and --set-default leaves the var overridable: once the host's virgl
  # advertises >= 4.3, `LIBGL_ALWAYS_SOFTWARE=0 ghostty` re-tests hardware GL
  # without a rebuild.
  ghostty = if prev.stdenv.hostPlatform.isLinux then
    let ghosttyFlake = inputs.ghostty.packages.${prev.stdenv.hostPlatform.system}.default;
    in prev.symlinkJoin {
      name = "ghostty-${ghosttyFlake.version}";
      paths = [ ghosttyFlake ];
      nativeBuildInputs = [ prev.makeWrapper ];
      postBuild = ''
        wrapProgram $out/bin/ghostty \
          --set-default LIBGL_ALWAYS_SOFTWARE 1
      '';
      inherit (ghosttyFlake) meta;
    }
  else
    unstablePkgs.ghostty-bin;
}
