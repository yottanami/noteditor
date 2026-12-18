# Non-flake entry point: `nix-build` builds the noteditor package, against the
# nixpkgs revision in flake.lock unless another `pkgs` is passed.
{
  pkgs ? import ./nix/pinned.nix,
}:

pkgs.callPackage ./nix/package.nix {
  noteditorEmacs = pkgs.callPackage ./nix/emacs.nix { };
}
