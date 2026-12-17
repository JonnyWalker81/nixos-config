# `ticket KEY [slug words...]`: a worktree for the ticket in the join workspace
# and a Rex session (on cipher by default, -S to choose) with Claude in the
# workspace root and Neovim in the worktree. Imported by the users that run
# it: cipher (the host) and phantom (the Mac it is started from). rex, claude
# and nvim come from the user's PATH. See ticket.sh.
{ pkgs, ... }:
{
  home.packages = [
    (pkgs.writeShellApplication {
      name = "ticket";
      runtimeInputs = with pkgs; [ git jq gnused coreutils gnugrep ];
      text = builtins.readFile ./ticket.sh;
    })
  ];
}
