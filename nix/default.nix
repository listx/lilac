{
  lilacGitVersion ? "unknown",
}:
let
  sources = import ./sources.nix; # (ref:import sources.nix)
in
import sources.nixpkgs {
  system = builtins.currentSystem;
  config = { };
  overlays = [
    (final: prev: {
      # (ref:import packages.nix)
      lilacPkgs = import ./packages.nix {
        pkgs = prev;
        fetchFromGitHub = prev.fetchFromGitHub;
        inherit lilacGitVersion;
      };
    })
  ];
}
