# Settings every Linux machine here shares, with or without a screen: the VMs
# through vm-shared.nix, and the contabo server directly.
{
  pkgs,
  lib,
  currentSystemUser,
  ...
}:

{
  services.journald.settings.Journal.SystemMaxUse = "100M";
  nix = {
    package = pkgs.nixVersions.latest;

    settings = {
      # Moved here from nix.extraOptions: nix.settings is type-checked and merges
      # with other modules, whereas extraOptions is appended to nix.conf verbatim.
      experimental-features = [ "nix-command" "flakes" ];

      # Nix's default is false; this was previously turned on. With direnv
      # gcroots present, keep-outputs revives build-only closures (compilers,
      # rustc-bootstrap, fetched source tarballs) on top of every pinned dev
      # shell -- measured at 3.83 GiB on a single shell, and the reason 51,575
      # of 68,857 store entries were .drv files.
      keep-outputs = false;

      # keep-derivations is deliberately absent: `true` is already Nix's default,
      # so the old line was a no-op. It is the cheap half (~18 MB per shell) and
      # must NOT be inverted -- keep-derivations=false + keep-outputs=true is
      # exactly backwards.

      # Deduplicate (hardlink) paths as they enter the store. Currently saving
      # ~36.9 GiB. Reassess when nix moves past 2.31.3.
      auto-optimise-store = true;

      # Binary caches for faster builds
      substituters = [ "https://cache.nixos.org" ];
      trusted-public-keys = [ "cache.nixos.org-1:6NCHdD59X431o0gWypbMrAURkbJ16ZPMQFGspcDShjY=" ];

      # Emergency valve for the real failure mode: when free space in the store
      # drops below min-free DURING A BUILD, Nix collects until max-free is
      # available. Build-time only -- complements the timer, does not replace it.
      min-free = 20 * 1024 * 1024 * 1024; # 20 GiB
      max-free = 60 * 1024 * 1024 * 1024; # 60 GiB
    };

    # Daily GC of generations older than 14 days. The timer already carries
    # Persistent=true, so triggers missed while the VM was suspended catch up.
    # Do NOT add --max-freed: removeOldGenerations() runs unconditionally before
    # collectGarbage(), so --max-freed can only make this free less.
    gc = {
      automatic = true;
      dates = "daily";
      randomizedDelaySec = "45min";
      options = "--delete-older-than 14d";
    };
  };

  # nix-collect-garbage has no age heuristic for indirect gcroots, and Nix only
  # auto-prunes dangling links under gcroots/auto -- never gcroots/per-user.
  # Measured: 633 store paths / 8.40 GiB pinned EXCLUSIVELY by direnv roots
  # (~16 GiB once the processes holding the shared half exit), across 16 .direnv
  # dirs untouched for over a year, plus 32 permanently-dangling legacy roots.
  # Unpin BEFORE collecting -- the ordering is load-bearing.
  systemd.services.nix-direnv-prune = {
    description = "Unpin dormant direnv dev-shell gcroots before nix-gc";
    before = [ "nix-gc.service" ];
    wantedBy = [ "nix-gc.service" ]; # Wants, not Requires: never block the GC
    serviceConfig.Type = "oneshot";
    path = with pkgs; [ coreutils findutils ];
    script = ''
      # Scan the whole home, not just Repositories -- dormant layout dirs turn
      # up under ~/scratch too. Do NOT add -L to find: `-L ... -xtype l` matches
      # LIVE symlinks and would defeat the -mtime gate entirely.
      home=${lib.escapeShellArg "/home/${currentSystemUser}"}
      if [ -d "$home" ]; then
        find "$home" -xdev -maxdepth 6 -type d -name .direnv -mtime +365 \
          -prune -print -exec rm -rf {} + || true
      fi
      # Every root under gcroots/per-user points into a .direnv path, so this
      # cannot collateral-damage a profile or channel root.
      find /nix/var/nix/gcroots/per-user -maxdepth 2 -xtype l -print -delete || true
    '';
  };

  # A systemd *user* timer (the home-manager nix.gc in users/common/services.nix)
  # only fires while the user has a running systemd instance. Linger was already
  # on at runtime but set imperatively; declaring it makes that reproducible.
  users.users.${currentSystemUser}.linger = true;

  nixpkgs.config.allowUnfree = true;

  # Set your time zone.
  time.timeZone = "America/Los_Angeles";

  # At least four sources, so chrony can always form a majority. With only two
  # servers a single stale one deadlocks source selection: after a Parallels host
  # suspend the live server reports the true (huge) offset while the other still
  # holds its pre-freeze sample, chrony marks both as falsetickers (`^x` in
  # `chronyc sources`), selects neither, and `chronyc makestep` becomes a silent
  # no-op. Outvoting the outlier lets the clock step back on its own after a freeze.
  networking.timeServers = [
    "0.pool.ntp.org"
    "1.pool.ntp.org"
    "2.pool.ntp.org"
    "3.pool.ntp.org"
    "time.cloudflare.com"
  ];
  services.timesyncd.enable = true;

  # The global useDHCP flag is deprecated, therefore explicitly set to false here.
  # Per-interface useDHCP will be mandatory in the future, so this generated config
  # replicates the default behaviour.
  networking.useDHCP = false;

  # Don't require password for sudo
  security.sudo.wheelNeedsPassword = false;

  # Virtualization settings
  virtualisation.docker.enable = true;

  # VM performance optimizations
  boot.kernel.sysctl = {
    "vm.swappiness" = 1;
    "vm.dirty_background_ratio" = 5;
    "vm.dirty_ratio" = 10;
    "vm.vfs_cache_pressure" = 50;
  };

  # Memory optimization
  zramSwap.enable = true;
  zramSwap.memoryPercent = 25;

  # Define a user account. Don't forget to set a password with ‘passwd’.
  users.mutableUsers = false;

  # Run unpatched, dynamically linked binaries from outside the Nix store.
  # NixOS ships only a stub at /lib/ld-linux-aarch64.so.1, so generic-Linux
  # releases dropped into ~/.local/bin (e.g. the plannotator CLI) die with
  # "Could not start dynamically linked executable". nix-ld replaces that stub
  # with a shim that resolves the interpreter and libraries via NIX_LD.
  # NOTE: NIX_LD arrives via environment.sessionVariables, so a fresh login
  # shell is required after the rebuild.
  programs.nix-ld.enable = true;

  # /bin/bash was created imperatively in 2023 and pointed at a store path that
  # has since been garbage-collected, so every `#!/bin/bash` script died with
  # "bad interpreter: /bin/bash: no such file or directory". Declaring it here
  # keeps it pointing at a live bash and makes it part of the system closure,
  # so it is a GC root and cannot dangle again. L+ (not L) is required: plain L
  # refuses to touch a path that already exists, and the stale symlink counts.
  #
  # Claude Code session scratchpads live under /tmp/claude-<uid>, and /tmp is on
  # the root disk here with no age-based cleanup, so dead sessions' scratchpads
  # (full repo copies with their own .terraform/ and target/) piled up to 91G in
  # a week. Age them out after 7 days untouched; systemd-tmpfiles-clean runs daily.
  systemd.tmpfiles.rules = [
    "L+ /bin/bash - - - - ${pkgs.bash}/bin/bash"
    "d /tmp/claude-1000 0700 ${currentSystemUser} users 7d"
  ];

  environment.systemPackages = with pkgs; [
    asciidoc
    cachix
    carbonyl
    gnumake
    killall
    niv
    vim-full
  ];

  # Enable the OpenSSH daemon.
  services.openssh.enable = true;
  services.openssh.settings.PermitRootLogin = "no";

  # Tailscale: runs tailscaled and puts the `tailscale` CLI on PATH.
  # Joining the tailnet is a one-time `sudo tailscale up` after the switch.
  services.tailscale.enable = true;
}
