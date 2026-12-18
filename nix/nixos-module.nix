# NixOS module for noteditor.
#
# Registers noteditor as a selectable login window-manager session (the
# modern, display-manager-agnostic way) and optionally configures the Dunst
# notification daemon that the WM expects.
{
  config,
  lib,
  pkgs,
  ...
}:

let
  cfg = config.programs.noteditor;
  opts = import ./module-options.nix { inherit lib; };

  # Only the plugin switches the configuration set go to the package, so a
  # plugin's own switch wins over its category's (ideas#1151); the apps all
  # go (ideas#1152).  Unknown names are errors listing the known ones.
  package = cfg.package.override {
    plugins = opts.pluginChoices cfg.plugins;
    apps = opts.appChoices cfg.apps;
  };

  # dunst passes the link to the browser, so the default app (which opens a
  # new window: "xdg-open https://") becomes plain xdg-open for it.
  dunstBrowser =
    if cfg.apps.browser == "xdg-open https://" then
      "${pkgs.xdg-utils}/bin/xdg-open"
    else
      cfg.apps.browser;
in
{
  imports = [
    # Both live under apps now (ideas#1152).
    (lib.mkRenamedOptionModule
      [ "programs" "noteditor" "dunstBrowser" ]
      [ "programs" "noteditor" "apps" "browser" ]
    )
    (lib.mkRenamedOptionModule
      [ "programs" "noteditor" "enableDunst" ]
      [ "programs" "noteditor" "apps" "notifications" ]
    )
  ];

  options.programs.noteditor = {
    enable = lib.mkEnableOption "noteditor, an Emacs/EXWM window manager and IDE";

    package = lib.mkPackageOption pkgs "noteditor" { };

    plugins = opts.pluginsOption;

    apps = opts.appsOption;
  };

  config = lib.mkIf cfg.enable {
    environment.systemPackages = [ package ];

    # Makes "noteditor" appear in the session list of any display manager
    # (gdm, sddm, lightdm, greetd) via the package's providedSessions.
    services.displayManager.sessionPackages = [ package ];

    services.dunst = lib.mkIf cfg.apps.notifications {
      enable = true;
      settings = {
        global = {
          browser = dunstBrowser;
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
