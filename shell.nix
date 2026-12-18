# Development shell: noteditor's Emacs plus the command-line tools it shells
# out to.  `nix-shell` uses the nixpkgs in flake.lock; the flake's
# `devShells.default` is this same shell.
{
  pkgs ? import ./nix/pinned.nix,
}:

pkgs.mkShell {
  packages = [
    (pkgs.callPackage ./nix/emacs.nix { })
    pkgs.fd
    pkgs.silver-searcher-ng
    pkgs.nixd
  ];
}
