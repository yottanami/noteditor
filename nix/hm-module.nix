# The Home Manager module (ideas#1153): noteditor for Nix users on any
# distribution, with the same `plugins' and `apps' options as the NixOS
# module and user.el as an option.
#
# Home Manager doesn't install the window-manager session: a display manager
# outside NixOS can't see the Nix profile.  `noteditor-install-session' does
# that, once, with sudo (see the README).
{
  config,
  lib,
  pkgs,
  ...
}:

let
  cfg = config.programs.noteditor;
  opts = import ./module-options.nix { inherit lib; };

  package = cfg.package.override {
    plugins = opts.pluginChoices cfg.plugins;
    apps = opts.appChoices cfg.apps;
  };

  dunstBrowser =
    if cfg.apps.browser == "xdg-open https://" then
      "${pkgs.xdg-utils}/bin/xdg-open"
    else
      cfg.apps.browser;
in
{
  options.programs.noteditor = {
    enable = lib.mkEnableOption "noteditor, an Emacs/EXWM window manager and IDE";

    package = lib.mkPackageOption pkgs "noteditor" { };

    finalPackage = lib.mkOption {
      type = lib.types.package;
      readOnly = true;
      default = package;
      description = "The package with the plugins and apps chosen here, as installed.";
    };

    plugins = opts.pluginsOption;

    apps = opts.appsOption;

    userConfig = lib.mkOption {
      type = lib.types.nullOr lib.types.lines;
      default = null;
      example = ''
        (setq noteditor-apps '((terminal . "xterm")))
      '';
      description = ''
        The contents of ~/.config/noteditor/user.el, which noteditor loads
        before its plugins, so it can set noteditor-disabled-plugins and
        the like.  Null leaves the file alone.
      '';
    };

    userConfigFile = lib.mkOption {
      type = lib.types.nullOr lib.types.path;
      default = null;
      description = "A file to use as ~/.config/noteditor/user.el, instead of userConfig.";
    };
  };

  config = lib.mkIf cfg.enable {
    # Renamed plugin options (ideas#1171) say so.
    warnings = opts.pluginWarnings cfg.plugins;

    assertions = [
      {
        assertion = cfg.userConfig == null || cfg.userConfigFile == null;
        message = "programs.noteditor: set userConfig or userConfigFile, not both";
      }
    ];

    home.packages = [ package ];

    xdg.configFile."noteditor/user.el" =
      if cfg.userConfig != null then
        # With the cookie, as Emacs 31 expects of every Lisp file (ideas#1158).
        { text = ";;; user.el -*- lexical-binding: t; -*-\n" + cfg.userConfig; }
      else
        lib.mkIf (cfg.userConfigFile != null) { source = cfg.userConfigFile; };

    services.dunst = lib.mkIf cfg.apps.notifications {
      enable = true;
      settings = import ./dunst.nix { browser = dunstBrowser; };
    };
  };
}
