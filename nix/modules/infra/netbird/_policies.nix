# Who may reach whom. A person's devices reach each other on every port; nothing connects different people.
# The `Default` policy of a new account allows everything between everyone; delete it in the dashboard once these
# are applied, so these are the only rules.
{ config, lib, ... }: {
  resource.netbird_policy = lib.listToAttrs (map
    (person:
      let
        group = "${person.name}-workstations";
        id = config.resource.netbird_group.${group} "id";
      in
      lib.nameValuePair group {
        name = group;
        description = "${person.name}'s own machines reach each other on every port";
        enabled = true;
        rule = [{
          name = group;
          action = "accept";
          bidirectional = true;
          enabled = true;
          protocol = "all";
          sources = [ id ];
          destinations = [ id ];
        }];
      })
    config.people);
}
