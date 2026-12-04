{ pkgs }:
let
  sources = import ./sources.nix;
  logo = pkgs.writeShellScriptBin "logo" ''
    set -euo pipefail
    echo -e "\n$(tput setaf 4)"
    echo Lilac | ${pkgs.figlet}/bin/figlet
    echo -e "$(tput sgr0)\n"
    echo "Using nixpkgs commit: ${sources.nixpkgs.rev} ${pkgs.lib.version}"
    echo
  '';
  lilac-git-version = pkgs.writeShellScriptBin "lilac-git-version" ''
    set -euo pipefail
    cd "$LILAC_PROJECT_ROOT"
    version="$(git describe --abbrev=10 --always --dirty)"
    if [[ ! -f .lilac-git-version ]] || [[ "$(<.lilac-git-version)" != "$version" ]]; then
      tmp="$(mktemp .lilac-git-version.XXXXXX)"
      echo "$version" >"$tmp"
      mv -f "$tmp" .lilac-git-version
    fi
  '';
  lilac = pkgs.writeShellScriptBin "lilac" ''
    set -euo pipefail
    ${lilac-git-version}/bin/lilac-git-version
    cabal run lilac -v0 -j -- +RTS -N -RTS "$@"
  '';
  lilac-nix = pkgs.writeShellScriptBin "lilac-nix" ''
    set -euo pipefail
    result/bin/lilac "$@"
  '';
in
[
  logo
  lilac
  lilac-git-version
  lilac-nix
]
