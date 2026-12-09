# The people on the network. Each gets a group `<name>-workstations` for their devices, a policy that lets those
# devices reach each other, and (once they have signed in with Google and been approved) an auto-group on their
# user, so every device they enroll lands in that group. Who they are is listed in _people.nix.
{ lib, ... }: {
  options.people = lib.mkOption {
    default = [ ];
    description = "People with access to the NetBird network";
    type = lib.types.listOf (lib.types.submodule {
      options = {
        name = lib.mkOption {
          type = lib.types.str;
          description = "First name, used for the group `<name>-workstations`";
        };
        email = lib.mkOption {
          type = lib.types.str;
          description = "Their Google address, for the record: the same email can exist as several users";
        };
        userId = lib.mkOption {
          type = lib.types.nullOr lib.types.str;
          default = null;
          description = ''
            Id of their user once they have signed in and been approved (nix run .#mynx-netbird-user-info);
            null until then, and only their group and policy are created
          '';
        };
      };
    });
  };
}
