let
  pkgs = import ./nix/default.nix { };
in
pkgs.lilacPkgs.devShell
