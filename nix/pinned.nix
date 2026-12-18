# The nixpkgs the flake is locked to (flake.lock), for the non-flake entry
# points, so `nix-build` and `nix-shell` use the same revision as `nix build`.
let
  lock = builtins.fromJSON (builtins.readFile ../flake.lock);
  locked = lock.nodes.${lock.nodes.root.inputs.nixpkgs}.locked;
in
import (fetchTarball {
  url = "https://github.com/${locked.owner}/${locked.repo}/archive/${locked.rev}.tar.gz";
  sha256 = locked.narHash;
}) { }
