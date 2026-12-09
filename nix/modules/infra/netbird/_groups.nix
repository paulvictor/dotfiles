# One group per person for their devices. Members are not listed: they arrive through the auto-groups of the
# person's user (see _users.nix), and `ignore_changes` keeps `apply` from emptying a group it does not know the
# members of.
{ config, lib, ... }: {
  resource.netbird_group = lib.listToAttrs (map
    (person: lib.nameValuePair "${person.name}-workstations" {
      name = "${person.name}-workstations";
      lifecycle.ignore_changes = [ "peers" ];
    })
    config.people);
}
