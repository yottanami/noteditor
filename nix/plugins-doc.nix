# docs/plugins.org, generated from the plugin manifest (ideas#1143).  The
# flake's `plugins-doc' check fails when the committed page and this differ;
# regenerate with
#   nix build .#plugins-doc && cp result docs/plugins.org
{
  lib,
  manifest ? import ./plugins.nix,
}:

let
  code = s: "=${s}=";
  list = xs: if xs == [ ] then "none" else lib.concatMapStringsSep ", " code xs;

  tool =
    t:
    if builtins.isAttrs t && t ? firstOf then
      "${code (lib.head t.firstOf)} (or ${
        lib.concatMapStringsSep ", " code (lib.tail t.firstOf)
      } where nixpkgs lacks it)"
    else if builtins.isAttrs t then
      "${code t.withPackages} with ${lib.concatStringsSep ", " t.packages}"
    else
      code t;
  tools = ts: if ts == [ ] then "none" else lib.concatMapStringsSep ", " tool ts;

  sessions =
    s:
    if s == [ "editor" ] then
      "editor only"
    else if s == [ "wm" ] then
      "window manager only"
    else
      "editor and window manager";

  categories = lib.unique (map (p: p.category) manifest);

  plugin =
    p:
    ''
      *** ${p.name}
      ${p.description}.

      - Category: ${code p.category}
      - On by default: ${
        if p.category == "core" then
          "yes, always (core can't be turned off)"
        else if p.default then
          "yes"
        else
          "no"
      }
      - Loads in: ${sessions p.sessions}
      - Emacs packages: ${list p.emacsPackages}
      - Tools on the launchers' =PATH=: ${tools p.tools}
    ''
    + lib.optionalString (p.env != { }) ''
      - Environment: ${lib.concatMapStringsSep ", " code (lib.attrNames p.env)}
    ''
    + ''
      - Elisp: =lisp/${p.file}=
    '';

  category = c: ''
    ** ${c}
    ${lib.concatMapStringsSep "\n" plugin (lib.filter (p: p.category == c) manifest)}'';
in
''
  #+TITLE: Plugins

  Every plugin noteditor has, generated from =nix/plugins.nix=; don't edit this
  page by hand.  To turn plugins on and off, see "Choosing plugins" in the
  README; to write one, see =docs/adding-a-plugin.org=.

  ${lib.concatMapStringsSep "\n" category categories}''
