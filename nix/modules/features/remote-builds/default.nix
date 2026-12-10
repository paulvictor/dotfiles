# Distributed builds: a host that imports remote-builder is a build machine (anarki), a host that imports
# remote-buildee offloads builds to every such machine.
{ self, ... }: {
  flake.modules.nixos.remote-builder = { lib, pkgs, ... }: {
    options.custom.remoteBuilder = {
      hostName = lib.mkOption {
        type = lib.types.str;
        example = "anarki.mesh.internal";
        description = ''
          Name this machine is reached at over ssh by the hosts that offload builds to it. Use the full name: the
          nix daemon of those hosts connects as root, and a bare name depends on the resolver's search domains.
        '';
      };
      buildMachine = lib.mkOption {
        type = lib.types.submodule { freeformType = lib.types.attrsOf lib.types.anything; };
        description = ''
          This machine's entry in `nix.buildMachines` of the hosts that use it, without `hostName` (set from the
          option above) and `sshKey` (a secret of the host that connects). Single values can be overridden.
        '';
      };
    };

    config = {
      custom.remoteBuilder.buildMachine = {
        systems = lib.mkDefault [ "x86_64-linux" "aarch64-linux" ];
        maxJobs = lib.mkDefault 32;
        speedFactor = lib.mkDefault 8;
        supportedFeatures = lib.mkDefault [ "nixos-test" "benchmark" "big-parallel" "kvm" ];
        sshUser = lib.mkDefault "builder";
        protocol = lib.mkDefault "ssh-ng";
      };

      users.users.builder = {
        isSystemUser = true;
        group = "builder";
        shell = pkgs.bash;
        hashedPassword = "!";
        openssh.authorizedKeys.keys = [
          "ssh-ed25519 AAAAC3NzaC1lZDI1NTE5AAAAIM1EJE3rRE8HVOHGSreCV5WAOTBMErTiCJTAChsUAS4f"
        ];
      };
      users.groups.builder = { };

      nix.settings.trusted-users = [ "builder" ];

      services.openssh.settings.AllowUsers = [ "builder" ];
    };
  };

  flake.modules.nixos.remote-buildee = { config, lib, ... }:
    let
      # Every other host that imports remote-builder
      builders = lib.pipe self.nixosConfigurations [
        (lib.filterAttrs (_: builder: builder.config.networking.hostName != config.networking.hostName))
        (lib.filterAttrs (_: builder: lib.hasAttrByPath [ "custom" "remoteBuilder" ] builder.config))
      ];
    in
    {
      sops.secrets."builder-key" = {
        sopsFile = ../../../secrets/builder-key.conf;
        format = "binary";
        mode = "0400";
      };

      environment.etc."nix/build-capacity.conf".text = ''
        max-jobs = 2
      '';
      nix.extraOptions = ''
        !include /etc/nix/build-capacity.conf
      '';

      # The nix daemon connects as root, so each builder's host key must be accepted once by hand before the
      # first build: `sudo ssh builder@<its custom.remoteBuilder.hostName>` and answer yes.
      nix.distributedBuilds = true;
      nix.settings.builders-use-substitutes = true;
      nix.buildMachines = lib.mapAttrsToList
        (_: builder:
          builder.config.custom.remoteBuilder.buildMachine // {
            inherit (builder.config.custom.remoteBuilder) hostName;
            sshKey = config.sops.secrets."builder-key".path;
          })
        builders;
    };
}
