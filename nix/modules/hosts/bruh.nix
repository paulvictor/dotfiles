# The nix cache (modules/features/nix-cache): a headless box on the NetBird network, nothing else.
# The home-manager side is off: no desktop, no dotfiles.
{ config, ... }: {
  hosts.bruh = {
    profiles = with config.profiles; [ minimal ];
    stateVersion = "26.11";

    # deploy-rs and `ssh bruh`; reachable by this name once enrolled in NetBird, the first deploy goes by IP
    deploy.hostname = "bruh.mesh.internal";

    nixos = {
      # Enable once its host key is a sops recipient and the cache keys exist (secrets/cache-key.pub, ...)
      features = with config.features.nixos; [
        networking
        # netbird-client
        # nix-cache
      ];
      modules = [
        ./_bruh-hardware.nix
        ({ pkgs, ... }: {
          boot.kernelPackages = pkgs.linuxPackages_6_18;
          boot.loader.systemd-boot.enable = true;
          boot.loader.efi.canTouchEfiVariables = true;
        })
      ];
    };

    home.enable = false;
  };
}
