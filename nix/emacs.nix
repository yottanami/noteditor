# An Emacs with every package noteditor's plugins need baked in at build time.
#
# The package list comes from the plugin manifest (nix/plugins.nix): each
# plugin's `emacsPackages'.  All dependencies are resolved here by Nix --
# nothing is downloaded at runtime.  The result is a single `emacs' binary
# whose load-path already contains each package (native-compiled).
{
  lib,
  emacs,
  emacsPackagesFor,
  fetchFromGitHub,
  plugins ? import ./plugins.nix,
}:

let
  emacsPkgs = emacsPackagesFor emacs;

  # Packages nixpkgs' Emacs set doesn't have, built here.  A manifest entry
  # names them like any other package.
  extraEmacsPackages = {
    # MELPA's recipe data in nixpkgs lists no dependencies for edbi (it has
    # none since the 2026-12 nixpkgs), so it fails to byte-compile on
    # (require 'epc).  Give it back the one it needs (ideas#1158).
    edbi = emacsPkgs.edbi.overrideAttrs (old: {
      packageRequires = (old.packageRequires or [ ]) ++ [ emacsPkgs.epc ];
    });

    # Pinned to a specific commit for reproducibility.
    helm-ag = emacsPkgs.melpaBuild {
      pname = "helm-ag";
      version = "0.62-unstable-2023-12-31";
      src = fetchFromGitHub {
        owner = "syohex";
        repo = "emacs-helm-ag";
        rev = "a7b43d9622ea5dcff3e3e0bb0b7dcc342b272171";
        hash = "sha256-bIuZPMsY0iwkUFOfB6rGno0WvlPtbqqgujwhUb6nTLw=";
      };
      packageRequires = [ emacsPkgs.helm ];
      meta = {
        description = "Helm interface to the silver searcher (ag)";
        homepage = "https://github.com/syohex/emacs-helm-ag";
        license = lib.licenses.gpl3Plus;
      };
    };
  };

  # A manifest name to its package: `extraEmacsPackages' first, then the Emacs
  # set, where a dotted name is an attribute path
  # (treesit-grammars.with-all-grammars: every tree-sitter grammar, which the
  # `emacsWithPackages' wrapper puts on `treesit-extra-load-path').
  resolve =
    epkgs: name:
    extraEmacsPackages.${name} or (lib.attrByPath (lib.splitString "." name)
      (throw "noteditor: plugin manifest names Emacs package `${name}', which emacsPackages doesn't have")
      epkgs
    );

  names = lib.unique (lib.concatMap (p: p.emacsPackages) plugins);
in
emacsPkgs.emacsWithPackages (epkgs: map (resolve epkgs) names)
