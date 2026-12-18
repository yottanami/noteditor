# The NixOS module's `plugins' and `apps' options (ideas#1151, #1152),
# generated from nix/plugins.nix and nix/apps.nix.
#
# Each category and plugin is a submodule that works out, from its own
# options' priorities, which switches the configuration actually set
# (`choices'), so a plugin's own switch wins over its category's, as in
# nix/choices.nix.  Unknown names land in a freeform attribute instead of
# failing as "option does not exist", so `checkKnown' can say which names
# are valid (ideas#1152 c7).
{ lib }:

let
  manifest = import ./plugins.nix;
  appSpecs = import ./apps.nix;
  categories = lib.unique (map (p: p.category) manifest);
  inCategory = c: lib.filter (p: p.category == c) manifest;
  isSet = opt: opt.highestPrio < (lib.mkOptionDefault { }).priority;

  # Plugins renamed since a release, by category: old name -> new.  The old
  # option keeps working for one release with a warning (ideas#1171: the
  # editor plugin is basics, so no plugin shares a name with a category).
  renamed = {
    editor = {
      editor = "basics";
    };
  };
  renamedIn = c: renamed.${c} or { };
  freeform = lib.types.attrsOf lib.types.anything;

  # Choices made under `where', in `scope': fails naming any key that isn't one.
  checkKnown =
    where: known: given:
    let
      unknown = lib.filter (n: !(lib.hasPrefix "_" n)) (lib.subtractLists known (lib.attrNames given));
    in
    if unknown == [ ] then
      true
    else
      throw "noteditor: programs.noteditor.${where} has no ${lib.concatStringsSep ", " unknown}; the names are ${
        lib.concatStringsSep ", " (lib.subtractLists [ "choices" "warnings" ] known)
      }";

  pluginModule =
    c: p:
    { options, config, ... }:
    {
      freeformType = freeform;
      options.enable = lib.mkOption {
        type = lib.types.bool;
        default = p.default;
        description = "Build the ${p.name} plugin in: ${p.description}.";
      };
      options.choices = lib.mkOption {
        internal = true;
        readOnly = true;
        type = lib.types.attrs;
        default =
          assert checkKnown "plugins.${c}.${p.name}" [ "enable" "choices" ] config;
          lib.optionalAttrs (isSet options.enable) { inherit (config) enable; };
      };
    };

  categoryModule =
    c:
    { options, config, ... }:
    let
      names = map (p: p.name) (inCategory c);
    in
    {
      freeformType = freeform;
      imports = lib.mapAttrsToList (old: new: lib.mkRenamedOptionModule [ old ] [ new ]) (renamedIn c);
      options = {
        # The renames' warnings, which the modules pass on to `warnings'.
        warnings = lib.mkOption {
          internal = true;
          type = lib.types.listOf lib.types.str;
          default = [ ];
        };
        enable = lib.mkOption {
          type = lib.types.bool;
          default = lib.any (p: p.default) (inCategory c);
          description =
            "Build every plugin in the ${c} category in. A plugin's own option wins over this one."
            + lib.optionalString (c == "core") " Core can't be turned off.";
        };
        choices = lib.mkOption {
          internal = true;
          readOnly = true;
          type = lib.types.attrs;
          default =
            assert checkKnown "plugins.${c}" (
              [
                "enable"
                "choices"
                "warnings"
              ]
              ++ names
              ++ lib.attrNames (renamedIn c)
            ) config;
            lib.optionalAttrs (isSet options.enable) { inherit (config) enable; }
            // lib.filterAttrs (_: v: v != { }) (lib.genAttrs names (n: config.${n}.choices));
        };
      }
      // lib.listToAttrs (
        map (
          p:
          lib.nameValuePair p.name (
            lib.mkOption {
              type = lib.types.submodule (pluginModule c p);
              default = { };
              description = "The ${p.name} plugin.";
            }
          )
        ) (inCategory c)
      );
    };

  pluginsModule =
    { config, ... }:
    {
      freeformType = freeform;
      options = lib.genAttrs categories (
        c:
        lib.mkOption {
          type = lib.types.submodule (categoryModule c);
          default = { };
          description = "The ${c} plugins.";
        }
      );
    };

  appsModule =
    { options, config, ... }:
    {
      freeformType = freeform;
      options =
        lib.mapAttrs (
          name: spec:
          lib.mkOption {
            type = if builtins.isBool spec.default then lib.types.bool else lib.types.str;
            inherit (spec) default;
            description = spec.description + lib.optionalString (spec ? key) " Key: ${spec.key}.";
          }
        ) appSpecs
        // {
          # Only the apps the configuration set: a default doesn't count, so
          # $TERMINAL and the like still choose those (ideas#1152 c8).
          choices = lib.mkOption {
            internal = true;
            readOnly = true;
            type = lib.types.attrs;
            default = lib.filterAttrs (n: _: isSet options.${n}) (
              lib.genAttrs (lib.attrNames appSpecs) (n: config.${n})
            );
          };
        };
    };
in
{
  inherit categories;

  pluginsOption = lib.mkOption {
    type = lib.types.submodule pluginsModule;
    default = { };
    description = "Which plugins to build in, by category and plugin (see nix/plugins.nix).";
  };

  appsOption = lib.mkOption {
    type = lib.types.submodule appsModule;
    default = { };
    description = "The default apps: what each fast-dial key and the session start (see nix/apps.nix).";
  };

  # Warnings from renamed plugin options, for the module's `warnings'.
  pluginWarnings =
    plugins:
    lib.concatMap (
      c: map (w: "noteditor, in programs.noteditor.plugins.${c}: ${w}") plugins.${c}.warnings
    ) categories;

  # The plugin choices the configuration set, for the package's `plugins'.
  pluginChoices =
    plugins:
    assert checkKnown "plugins" categories plugins;
    lib.filterAttrs (_: v: v != { }) (lib.genAttrs categories (c: plugins.${c}.choices));

  # The apps for the package's `apps'.
  appChoices =
    apps:
    assert checkKnown "apps" (lib.attrNames appSpecs ++ [ "choices" ]) apps;
    apps.choices;
}
