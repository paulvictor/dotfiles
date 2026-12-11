# The NetBird network itself: groups and access policies, managed through the management API of mynx.
#
#   nix run .#netbird.plan
#   nix run .#netbird.apply
#   nix run .#netbird.terraform -- state list                               # any other tofu command
#   nix run .#mynx-netbird-user-info                                        # users and their ids
#
# Separate from modules/infra/mynx (the droplet) on purpose: its own state, so a policy mistake cannot touch the
# machine. It needs a personal access token of the admin user (dashboard: Team > Users > your user > Create
# Token), read from pass (mynx/netbird/admin/access-token/terranix) unless NB_PAT is set.
# State lives in ~/.local/state/terranix/netbird: back it up, it is not in git.
#
# Group members are not managed here: devices join groups through the auto-groups of their user (dashboard) or
# of a setup key. The policies are the part to keep in code.
{ self, ... }: {
  perSystem = { pkgs, ... }:
    let
      domain = self.nixosConfigurations.mynx.config.services.netbird.server.domain;
    in
    {
      # Users with their ids, for the `userId` of a person in _people.nix
      packages.mynx-netbird-user-info = pkgs.writeShellApplication {
        name = "mynx-netbird-user-info";
        runtimeInputs = [ pkgs.curl pkgs.jq pkgs.pass ];
        text = ''
          token="''${NB_PAT:-$(pass show mynx/netbird/admin/access-token/terranix | head -1)}"
          curl -sS --fail-with-body -H "Authorization: Token $token" -H "Accept: application/json" \
            https://${domain}/api/users \
            | jq -r '.[] | [.id, .email, .role, .status] | @tsv'
        '';
      };

      terranix.terranixConfigurations.netbird = {
        workdir = ''"''${XDG_STATE_HOME:-$HOME/.local/state}/terranix/netbird"'';

        terraformWrapper = {
          # The netbird provider is not in nixpkgs: `init` downloads it from the registry
          package = pkgs.opentofu;
          extraRuntimeInputs = [ pkgs.pass ];
          prefixText = ''
            export NB_MANAGEMENT_URL="https://${domain}"
            export NB_PAT="''${NB_PAT:-$(pass show mynx/netbird/admin/access-token/terranix)}"
          '';
        };

        modules = [
          ./_people-type.nix
          ./_people.nix
          {
            # URL and token come from the environment, see the wrapper above
            terraform.required_providers.netbird.source = "netbirdio/netbird";
            provider.netbird = { };
          }
          ./_groups.nix
          ./_policies.nix
          ./_cache.nix
          ./_users.nix
        ];
      };
    };
}
