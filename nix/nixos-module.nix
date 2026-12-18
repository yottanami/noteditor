# NixOS module for noteditor.
#
# Registers noteditor as a selectable login window-manager session (the
# modern, display-manager-agnostic way) and optionally configures the Dunst
# notification daemon that the WM expects.
{
  config,
  lib,
  pkgs,
  options,
  ...
}:

let
  cfg = config.programs.noteditor;

  # Plugin choices (ideas#1151): one option per category and one per plugin,
  # each defaulting to the manifest.  Only the ones set in the configuration
  # are passed to the package, so a plugin's own switch wins over its
  # category's, as in nix/choices.nix.
  manifest = import ./plugins.nix;
  categories = lib.unique (map (p: p.category) manifest);
  inCategory = c: lib.filter (p: p.category == c) manifest;
  opts = options.programs.noteditor.plugins;
  isSet = opt: opt.highestPrio < (lib.mkOptionDefault { }).priority;
  choices = lib.filterAttrs (_: v: v != { }) (
    lib.genAttrs categories (
      c:
      lib.optionalAttrs (isSet opts.${c}.enable) { enable = cfg.plugins.${c}.enable; }
      // lib.listToAttrs (
        lib.concatMap (
          p:
          lib.optional (isSet opts.${c}.${p.name}.enable) (
            lib.nameValuePair p.name { enable = cfg.plugins.${c}.${p.name}.enable; }
          )
        ) (inCategory c)
      )
    )
  );
  package = cfg.package.override { plugins = choices; };
in
{
  options.programs.noteditor = {
    enable = lib.mkEnableOption "noteditor, an Emacs/EXWM window manager and IDE";

    package = lib.mkPackageOption pkgs "noteditor" { };

    plugins = lib.genAttrs categories (
      c:
      {
        enable = lib.mkOption {
          type = lib.types.bool;
          default = lib.any (p: p.default) (inCategory c);
          description =
            "Build every plugin in the ${c} category in. A plugin's own option wins over this one."
            + lib.optionalString (c == "core") " Core can't be turned off.";
        };
      }
      // lib.listToAttrs (
        map (
          p:
          lib.nameValuePair p.name {
            enable = lib.mkOption {
              type = lib.types.bool;
              default = p.default;
              description = "Build the ${p.name} plugin in: ${p.description}.";
            };
          }
        ) (inCategory c)
      )
    );

    enableDunst = lib.mkOption {
      type = lib.types.bool;
      default = true;
      description = "Configure and run the Dunst notification daemon for noteditor.";
    };

    dunstBrowser = lib.mkOption {
      type = lib.types.str;
      default = "${pkgs.xdg-utils}/bin/xdg-open";
      defaultText = lib.literalExpression ''"''${pkgs.xdg-utils}/bin/xdg-open"'';
      example = lib.literalExpression ''"''${pkgs.brave}/bin/brave --new-tab"'';
      description = "Command Dunst uses to open links in notifications.";
    };
  };

  config = lib.mkIf cfg.enable {
    environment.systemPackages = [ package ];

    # Makes "noteditor" appear in the session list of any display manager
    # (gdm, sddm, lightdm, greetd) via the package's providedSessions.
    services.displayManager.sessionPackages = [ package ];

    services.dunst = lib.mkIf cfg.enableDunst {
      enable = true;
      settings = {
        global = {
          browser = cfg.dunstBrowser;
          follow = "mouse";
          font = "Droid Sans 16";
          format = "<b>%s</b>\\n%b";
          frame_color = "#555555";
          frame_width = 2;
          geometry = "500x150-5+30";
          horizontal_padding = 8;
          icon_position = "off";
          line_height = 0;
          markup = "full";
          padding = 8;
          separator_color = "frame";
          separator_height = 2;
          transparency = 10;
          word_wrap = true;
        };

        urgency_low = {
          background = "#1d1f21";
          foreground = "#4da1af";
          frame_color = "#4da1af";
          timeout = 10;
        };

        urgency_normal = {
          background = "#1d1f21";
          foreground = "#70a040";
          frame_color = "#70a040";
          timeout = 15;
        };

        urgency_critical = {
          background = "#1d1f21";
          foreground = "#dd5633";
          frame_color = "#dd5633";
          timeout = 0;
        };

        shortcuts = {
          context = "mod4+grave";
          close = "mod4+shift+space";
        };
      };
    };
  };
}
