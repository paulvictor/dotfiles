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
        default = { };
        description = ''
          This machine's entry in `nix.buildMachines` of the hosts that use it, without `hostName` (set from the
          option above) and `sshKey` (a secret of the host that connects). Single values can be overridden.
        '';
        type = lib.types.submodule {
          options = {
            systems = lib.mkOption {
              type = lib.types.listOf lib.types.str;
              default = [ "x86_64-linux" "aarch64-linux" ];
            };
            maxJobs = lib.mkOption { type = lib.types.int; default = 32; };
            speedFactor = lib.mkOption { type = lib.types.int; default = 8; };
            supportedFeatures = lib.mkOption {
              type = lib.types.listOf lib.types.str;
              default = [ "nixos-test" "benchmark" "big-parallel" "kvm" ];
            };
            sshUser = lib.mkOption { type = lib.types.str; default = "builder"; };
            protocol = lib.mkOption { type = lib.types.str; default = "ssh-ng"; };
          };
        };
      };
    };

    config = {
      users.users.builder = {
        isSystemUser = true;
        group = "builder";
        shell = pkgs.bash;
        hashedPassword = "*"; # no password, but not "locked" ("!"): sshd without PAM refuses locked accounts even for keys
        openssh.authorizedKeys.keys = [
          (builtins.readFile ../../../secrets/builder-key.pub)
        ];
      };
      users.groups.builder = { };

      nix.settings.trusted-users = [ "builder" ];

      services.openssh.settings.AllowUsers = [ "builder" ];
    };
  };

  flake.modules.nixos.remote-buildee = { config, lib, ... }:
    let
      # Every host that imports remote-builder
      builders = lib.filterAttrs
        (_: builder: lib.hasAttrByPath [ "custom" "remoteBuilder" ] builder.config)
        self.nixosConfigurations;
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
