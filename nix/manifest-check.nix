# `nix flake check`'s `manifest' check (ideas#1150): the plugin manifest
# matches the tree.  Fails when an entry
#  - names an Emacs package or a tool nixpkgs doesn't have (evaluation stops
#    with the name, in nix/emacs.nix's or nix/package.nix's resolver),
#  - names an elisp file that isn't there,
#  - has a `pkg/use' or `use-package' for a package that isn't in its own
#    `emacsPackages' (or core's), or
#  - has an elisp file that doesn't load in `emacs --batch' with only its own
#    and core's packages, or whose `<name>/initialize' fails there.  The wm
#    plugin is only loaded: its initialize starts EXWM, which needs an X display.
{
  lib,
  pkgs,
  runCommand,
  noteditorEmacs,
  noteditor,
  src,
  plugins ? import ./plugins.nix,
}:

let
  core = lib.findFirst (
    p: p.category == "core"
  ) (throw "noteditor: the manifest has no core plugin") plugins;

  # Core is always on (ideas#1151): a manifest that switches it off by default
  # fails here, not at someone's startup.
  coreOn = lib.all (
    p:
    p.category != "core"
    || lib.assertMsg p.default "noteditor: plugin `${p.name}' is core, so its manifest default must be true"
  ) plugins;

  # An Emacs with only core's and this plugin's packages.
  emacsFor =
    p:
    pkgs.callPackage ./emacs.nix {
      plugins = [
        core
        p
      ];
    };

  checkOne =
    p:
    let
      file = src + "/lisp/${p.file}";
      allowed = lib.unique (core.emacsPackages ++ p.emacsPackages);
      initialize = if p.name == "wm" then "nil" else "(funcall (intern \"${p.name}/initialize\"))";
    in
    assert lib.assertMsg (builtins.pathExists file)
      "noteditor: plugin `${p.name}' names ${p.file}, which isn't in lisp/";
    ''
      echo "== ${p.name}"
      # Every package the file configures is the plugin's own (or core's).
      for pkg in $(grep -oE '\((pkg/use|use-package) [^ )]+' ${file} | awk '{print $2}' | sort -u); do
        case " ${lib.concatStringsSep " " allowed} " in
          *" $pkg "*) ;;
          *) echo "plugin ${p.name}: ${p.file} configures $pkg, which isn't in its emacsPackages"; exit 1 ;;
        esac
      done
      HOME=$(mktemp -d) NOTEDITOR_WM=${if p.name == "wm" then "true" else "false"} \
        ${emacsFor p}/bin/emacs --batch -L ${src}/lisp \
        --eval '(setq debug-on-error t)' \
        --eval "(require 'core/utils)" --eval "(require 'lib/pkg/core)" --eval "(pkg/initialize)" \
        --eval "(require 'plugins/${p.name}/core)" \
        --eval '${initialize}' \
        --eval "(unless (fboundp '${p.name}/initialize) (error \"no ${p.name}/initialize\"))" \
        --eval '(message "ok: ${p.name}")'
    '';
in
# Depending on the package and its Emacs means every manifest Emacs package
# and tool resolved: an unknown name stops evaluation with that name.
runCommand "noteditor-manifest-check" { } ''
  set -euo pipefail
  : "${noteditor} ${noteditorEmacs} ${lib.boolToString coreOn}"
  ${lib.concatMapStrings checkOne plugins}
  touch $out
''
