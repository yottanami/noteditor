# Which plugins a build has (ideas#1151): the manifest (nix/plugins.nix) plus
# the user's choices, shaped by category, then plugin:
#
#   noteditor.override {
#     plugins = {
#       web.enable = false;                  # a whole category
#       languages.java.enable = false;       # one plugin
#       languages.enable = false;            # every language ...
#       languages.python.enable = true;      # ... but Python
#     };
#   }
#
# A plugin's own switch wins over its category's; a plugin with neither keeps
# the manifest's `default'.  `core' can't be turned off.  An unknown category
# or plugin name is an evaluation error, so a typo doesn't pass silently.
{
  lib,
  manifest,
  choices ? { },
}:

let
  categories = lib.unique (map (p: p.category) manifest);
  inCategory = c: lib.filter (p: p.category == c) manifest;

  # Every choice names a real category, and a real plugin in it.
  checked = lib.mapAttrs (
    c: v:
    if !(lib.elem c categories) then
      throw "noteditor: plugin choices name category `${c}'; the categories are ${lib.concatStringsSep ", " categories}"
    else
      lib.mapAttrs (
        k: x:
        if k == "enable" then
          x
        else if lib.any (p: p.name == k) (inCategory c) then
          lib.mapAttrs (
            kk: xx:
            if kk == "enable" then
              xx
            else
              throw "noteditor: plugin choices name `${c}.${k}.${kk}'; a plugin takes only `enable'"
          ) x
        else
          throw "noteditor: plugin choices name `${c}.${k}', which is neither `enable' nor a plugin in ${c} (${
            lib.concatStringsSep ", " (map (p: p.name) (inCategory c))
          })"
      ) v
  ) choices;

  enabled =
    p:
    let
      c = checked.${p.category} or { };
    in
    if c ? ${p.name} && c.${p.name} ? enable then
      c.${p.name}.enable
    else if c ? enable then
      c.enable
    else
      p.default;

  resolve =
    p:
    let
      on = enabled p;
    in
    if p.category == "core" && !on then
      throw "noteditor: plugin `${p.name}' is core and can't be turned off"
    else
      p // { enabled = on; };
in
# deepSeq: check every choice now, even ones no plugin reads (a typo).
builtins.deepSeq checked (map resolve manifest)
