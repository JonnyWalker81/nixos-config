# Core package overlays -- terraform and parallels tools kernel extensions.
# Other overlays in this directory are auto-discovered by convention.
final: prev:
let
  # Override function to add our custom prl-tools to any kernel package set
  extendKernelPackages =
    kpkgs:
    kpkgs.extend (
      lpfinal: lpprev: {
        prl-tools = lpfinal.callPackage ../pkgs/parallels-tools { };
      }
    );
in
{
  terraform = final.callPackage ../pkgs/terraform-bin.nix { };
  pi-coding-agent = final.callPackage ../pkgs/pi-coding-agent.nix { };

  # Omarchy-style DWM/X11 helper scripts (rofi-driven command menu + cheatsheet)
  omarchy-menu = final.callPackage ../pkgs/omarchy-menu.nix { };
  omarchy-keys = final.callPackage ../pkgs/omarchy-keys.nix { };

  # Launch several Claude Code instances at once inside a herdr session
  herd-claude = final.callPackage ../pkgs/herd-claude.nix { };

  # Carbonyl: Chromium-based terminal web browser, prebuilt upstream binary.
  carbonyl = final.callPackage ../pkgs/carbonyl.nix { };

  # dinky: macOS tiling window manager, notarized upstream release.
  dinky = final.callPackage ../pkgs/dinky.nix { };

  # orbit: terminal UI for browsing AWS resources, read-only by default.
  orbit-tui = final.callPackage ../pkgs/orbit-tui.nix { };

  # plannotator-tui: review agent plans and replies in a Rex pane.
  plannotator-tui = final.callPackage ../pkgs/plannotator-tui.nix { };

  # nixos-26.05 ships pgadmin4 9.14, whose reverse-engineered-SQL ("resql") tests
  # fail: the test PostgreSQL reports an extra `pg_attver` column option that the
  # SQL fixtures do not expect. Test-only, but it leaves pgadmin4 uncached and
  # unbuildable on aarch64-linux. Skip just that suite (pgadmin/utils/route.py
  # appends it to every --pkg run unless `resql` is excluded); the browser suite
  # still runs. Switches itself off once the channel moves past 9.14.
  pgadmin4 =
    if prev.pgadmin4.version == "9.14" then
      prev.pgadmin4.overridePythonAttrs (old: {
        checkPhase =
          builtins.replaceStrings
            [ "--pkg browser --exclude " "python regression/runtests.py --pkg resql" ]
            [ "--pkg browser --exclude resql," "" ]
            old.checkPhase;
      })
    else
      prev.pgadmin4;

  # Override all kernel package sets to use our custom prl-tools
  linuxPackages = extendKernelPackages prev.linuxPackages;
  linuxPackages_6_6 = extendKernelPackages prev.linuxPackages_6_6;
  linuxPackages_6_1 = extendKernelPackages prev.linuxPackages_6_1;
  linuxPackages_latest = extendKernelPackages prev.linuxPackages_latest;
}
