# Contabo VPS: a headless server on the public internet, x86_64.
{ ... }:

{
  imports = [ ../hardware/contabo.nix ./linux-base.nix ];

  networking.hostName = "contabo";
  i18n.defaultLocale = "en_US.UTF-8";

  # The provider assigns a fixed address and runs no DHCP. This repo is public,
  # so the address lives only on the server, in the file this links to. Without
  # that file the machine boots with no network: a reinstall must put it back
  # (nixos-anywhere --extra-files). It matches the interface by MAC address.
  networking.useNetworkd = true;
  environment.etc."systemd/network/10-wan.network".source = "/var/lib/contabo/wan.network";

  # Keys only, reachable from the internet, so a Tailscale outage or an expired
  # Tailscale key cannot lock us out.
  services.openssh.settings = {
    PasswordAuthentication = false;
    KbdInteractiveAuthentication = false;
  };

  # Everything but SSH is reachable only over the tailnet (Rex is on 7297).
  networking.firewall = {
    enable = true;
    trustedInterfaces = [ "tailscale0" ];
  };
  services.tailscale.openFirewall = true;

  # Docker opens published ports past the firewall. Publish on localhost unless
  # a container asks for an address, so `-p 5432:5432` isn't on the internet.
  virtualisation.docker.daemon.settings = {
    ip = "127.0.0.1";
    default-network-opts.bridge."com.docker.network.bridge.host_binding_ipv4" = "127.0.0.1";
  };

  # A compose file that publishes on 0.0.0.0 overrides the localhost default
  # above, and Docker's own rules bypass the NixOS firewall. Docker consults
  # DOCKER-USER first, so drop new connections that arrive from the internet.
  networking.firewall.extraCommands = ''
    iptables -N DOCKER-USER 2>/dev/null || true
    iptables -C DOCKER-USER -i ens18 -m conntrack --ctstate NEW -j DROP 2>/dev/null ||
      iptables -I DOCKER-USER -i ens18 -m conntrack --ctstate NEW -j DROP
  '';
  networking.firewall.extraStopCommands = ''
    iptables -D DOCKER-USER -i ens18 -m conntrack --ctstate NEW -j DROP 2>/dev/null || true
  '';

  system.stateVersion = "26.11";
}
