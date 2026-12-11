# The users of the people who have signed in: an existing user is imported, then its role and auto-groups are
# kept in code. Everything else about the user (name, email) is read back, so it never shows as a change.
# People without a `userId` yet only get their group and policy.
{ config, lib, ... }:
let
  joined = lib.filter (person: person.userId != null) config.people;
in
{
  data.netbird_user = lib.listToAttrs (map
    (person: lib.nameValuePair person.name { id = person.userId; })
    joined);

  import = map
    (person: {
      to = "netbird_user.${person.name}";
      id = person.userId;
    })
    joined;

  resource.netbird_user = lib.listToAttrs (map
    (person:
      let existing = config.data.netbird_user.${person.name};
      in lib.nameValuePair person.name {
        is_service_user = false;
        name = existing "name";
        email = existing "email";
        role = "user";
        is_blocked = false;
        auto_groups = [
          (config.resource.netbird_group."${person.name}-workstations" "id")
        ] ++ map (group: config.resource.netbird_group.${group} "id") person.groups;
      })
    joined);
}
