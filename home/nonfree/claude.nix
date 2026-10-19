{pkgs, ...}: let
  inherit (import ./agents.nix {inherit pkgs;}) claudeLatest;
in {
  home.packages = [claudeLatest];
}
