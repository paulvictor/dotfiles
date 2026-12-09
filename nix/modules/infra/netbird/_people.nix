# Who is on the NetBird network. Add a person here, apply (`nix run .#netbird.apply`), have them sign in with Google
# and approve them in the dashboard, then put their id in `userId` (`nix run .#mynx-netbird-user-info`) and apply
# again. Their devices then land in `<name>-workstations` when they enroll.
_: {
  people = [
    {
      name = "paul";
      email = "paulvictor@gmail.com";
      # the Google user; the local admin with the same email is not listed on purpose
      userId = "ChUxMTMxMDIyMzQ2NzM4NjIyMzgzMzQSG2dvb2dsZS1kYzRtbG1oOWI2cTBwOHI2ZG5wMA";
    }
  ];
}
