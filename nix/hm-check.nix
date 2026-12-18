# The Home Manager module (ideas#1153 c1): a configuration that sets two
# plugins, one app and user.el gives the matching package and
# ~/.config/noteditor/user.el.
{
  lib,
  runCommand,
  homeManagerConfiguration,
  hmModule,
  pkgs,
}:

let
  home = homeManagerConfiguration {
    inherit pkgs;
    modules = [
      hmModule
      {
        home.username = "alice";
        home.homeDirectory = "/home/alice";
        home.stateVersion = "25.11";
        programs.noteditor = {
          enable = true;
          plugins.web.enable = false;
          plugins.languages.java.enable = false;
          apps.terminal = "xterm";
          userConfig = ''
            (setq noteditor-from-home-manager t)
          '';
        };
      }
    ];
  };
  cfg = home.config.programs.noteditor;
  plugins = map (p: p.name) cfg.finalPackage.enabledPlugins;
  installed = lib.any (p: p == cfg.finalPackage) home.config.home.packages;
in
assert lib.assertMsg (
  !(lib.elem "web" plugins)
) "noteditor: HM plugins.web.enable = false left web in";
assert lib.assertMsg (
  !(lib.elem "java" plugins)
) "noteditor: HM plugins.languages.java.enable = false left java in";
assert lib.assertMsg (lib.elem "python" plugins)
  "noteditor: HM dropped a plugin it didn't turn off";
assert lib.assertMsg (
  cfg.finalPackage.apps.terminal == "xterm"
) "noteditor: HM apps.terminal didn't reach the package";
assert lib.assertMsg installed "noteditor: HM didn't put the chosen package in home.packages";
runCommand "noteditor-home-manager" { } ''
  echo "plugins: ${lib.concatStringsSep " " plugins}"
  echo "apps.terminal: ${cfg.finalPackage.apps.terminal}"
  f=${home.config.home-files}/.config/noteditor/user.el
  echo "user.el:"; cat $f
  grep -qx '(setq noteditor-from-home-manager t)' $f
  # The first line is the lexical-binding cookie (ideas#1158).
  head -1 $f | grep -q 'lexical-binding: t' 
  # The installed noteditor reads that user.el.
  export HOME=$(mktemp -d) XDG_CONFIG_HOME=
  mkdir -p $HOME/.config/noteditor && cp $f $HOME/.config/noteditor/user.el
  ${cfg.finalPackage}/bin/noteditor --batch --eval \
    '(princ (format "loaded=%s terminal=%s\n" (bound-and-true-p noteditor-from-home-manager) (noteditor-app (quote terminal))))' \
    2>&1 | tee log | grep -x 'loaded=t terminal=xterm'
  touch $out
''
