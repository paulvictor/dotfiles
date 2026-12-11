# Access to the nix cache (host `cache`, feature nix-cache): people in `engg_data` reach the machines in
# `cache-servers` over ssh, nothing else. They sign in with Google; their devices land in `engg_data`
# through the auto-groups of their user (see _users.nix). The cache box is enrolled by hand (`sudo netbird up`,
# setup key from the dashboard); put its peer into `cache-servers` there.
{ config, ... }: {
  resource.netbird_group = {
    "cache-servers" = {
      name = "cache-servers";
      lifecycle.ignore_changes = [ "peers" ];
    };
    engg_data = {
      name = "engg_data";
      lifecycle.ignore_changes = [ "peers" ];
    };
  };

  resource.netbird_policy.cache = {
    name = "cache";
    description = "Workstations reach the nix cache over ssh";
    enabled = true;
    rule = [{
      name = "cache";
      action = "accept";
      bidirectional = false;
      enabled = true;
      protocol = "tcp";
      ports = [ "22" ];
      sources = [ (config.resource.netbird_group.engg_data "id") ];
      destinations = [ (config.resource.netbird_group."cache-servers" "id") ];
    }];
  };
}
