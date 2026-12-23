# A shared nix cache: one machine (host `cache`) whose store everyone pulls from and pushes to over ssh-ng, with
# one shared ssh key and one shared signing key that every machine keeps as sops secrets. Reachable over NetBird
# (policy in modules/infra/netbird).
#
# One-time setup, by hand:
#   ssh-keygen -t ed25519 -N '' -f cache-key                          # -> secrets/cache-key.pub, and
#   sops --encrypt --input-type binary cache-key > secrets/cache-key.conf    #    the private half, encrypted
#   nix-store --generate-binary-cache-key cache.mesh.internal-1 sec pub
#       # pub -> secrets/cache-public-key.pub (no trailing newline), sec -> secrets/cache-signing-key.conf (sops)
# A machine that uses the cache points `custom.nixCache.sshKeyFile` and `.signingKeyFile` at those two files (or at its own
# copies, encrypted for its own key with sops); the cache box itself needs neither secret.
#
# Pushers sign what they push: the signing key signs every build of a machine as it finishes, and `nix-cache-push`
# signs the closure again before copying, which covers paths built earlier. The cache box only checks the signature.
#
# Push:   nix build .#x --print-out-paths | nix-cache-push
# Leaver: block their NetBird user, delete their peers; rotate the keys if they could still reach the box.
{ inputs, ... }:
let
  publicKey = builtins.readFile ../../../secrets/cache-public-key.pub;
in
{
  # The machine that holds the cache
  flake.modules.nixos.nix-cache = { config, lib, pkgs, ... }: {
    users.users.nixcache = {
      isSystemUser = true;
      group = "nixcache";
      shell = pkgs.bash;
      hashedPassword = "*"; # no password, but not "locked" ("!"): sshd without PAM refuses locked accounts even for keys
      openssh.authorizedKeys.keys = [
        "command=\"${config.nix.package}/bin/nix-daemon --stdio\",restrict ${builtins.readFile ../../../secrets/cache-key.pub}"
      ];
    };
    users.groups.nixcache = { };
    services.openssh.settings.AllowUsers = [ "nixcache" ];

    systemd.services.nix-cache-expire = {
      description = "Delete cache paths nobody has fetched for 120 days";
      path = [ config.nix.package pkgs.findutils ];
      serviceConfig.Type = "oneshot";
      # names starting with a dot are nix's own (.links, .lock)
      script = ''
        find /nix/store -mindepth 1 -maxdepth 1 -not -name ".*" -atime +120 -print0 |
          xargs -0 -r nix store delete --recursive --skip-alive
      '';
    };
    systemd.timers.nix-cache-expire = {
      wantedBy = [ "timers.target" ];
      timerConfig = {
        OnCalendar = "daily"; # at midnight
        Persistent = true;
      };
    };

    nix.settings.trusted-public-keys = [ publicKey ];
    nix.settings.min-free = 20 * 1024 * 1024 * 1024;
    nix.settings.max-free = 50 * 1024 * 1024 * 1024;
  };

  # A machine that pulls from the cache and may push to it. Self-contained: another flake can import it
  # (`inputs.<this flake>.modules.nixos.nix-cache-client`) and set the two key files, which each user encrypts for
  # their own machine with sops (`sops --encrypt --input-type binary <key> > <file>`).
  flake.modules.nixos.nix-cache-client = { config, lib, pkgs, ... }:
    let
      cfg = config.custom.nixCache;
      signingKey = config.sops.secrets."cache-signing-key".path;
      # The daemon of the machine that connects is root, which reads the key from sops
      store = "ssh-ng://nixcache@${cfg.server}?ssh-key=${config.sops.secrets."cache-key".path}";
    in
    {
      imports = [ inputs.sops-nix.nixosModules.sops ];

      options.custom.nixCache = {
        sshKeyFile = lib.mkOption {
          type = lib.types.path;
          description = "sops-encrypted (binary) file with the shared ssh key of the cache, for this machine";
        };
        signingKeyFile = lib.mkOption {
          type = lib.types.path;
          description = "sops-encrypted (binary) file with the shared signing key of the cache, for this machine";
        };
        server = lib.mkOption {
          type = lib.types.str;
          default = "cache.mesh.internal";
          description = "Name the cache box is reached at";
        };
        publicKey = lib.mkOption {
          type = lib.types.str;
          default = publicKey;
          description = "Public half of the signing key, trusted for what comes from the cache";
        };
      };

      config = {
        sops.secrets."cache-key" = {
          sopsFile = cfg.sshKeyFile;
          format = "binary";
          mode = "0400";
        };
        sops.secrets."cache-signing-key" = {
          sopsFile = cfg.signingKeyFile;
          format = "binary";
          mode = "0400";
        };

        # The nix daemon connects as root without a prompt, so accept the host key once by hand before first use:
        # `sudo ssh nixcache@<server>` and answer yes.
        nix.settings = {
          substituters = [ store ];
          trusted-public-keys = [ cfg.publicKey ];
          secret-key-files = [ signingKey ]; # every build here is signed as it finishes
          connect-timeout = 5; # off the VPN the cache is down; do not stall every build for it
        };

        environment.systemPackages = [
          # Like cachix push: store paths on stdin, one per line
          (pkgs.writeShellScriptBin "nix-cache-push" ''
            set -e
            nix=${config.nix.package}/bin/nix
            while read -r path; do
              sudo "$nix" store sign --recursive --key-file ${signingKey} "$path"
              sudo "$nix" copy --to '${store}' "$path"
            done
          '')
        ];
      };
    };
}
