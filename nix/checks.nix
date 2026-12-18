# Flake checks for plugin choices (ideas#1151).
#   minimal       only core built in; both launchers start in `emacs --batch'
#   full          every plugin built in; both launchers start
#   bindings      a plugin switched off in user.el leaves none of its key
#                 bindings or commands (one binding per plugin that has any)
#   nixos-plugins the NixOS module's plugin options reach the package
{
  lib,
  pkgs,
  runCommand,
  noteditor,
  nixosSystem,
  nixosModule,
  overlay,
}:

let
  manifest = import ./plugins.nix;
  categories = lib.unique (map (p: p.category) manifest);
  inCategory = c: lib.filter (p: p.category == c) manifest;

  minimalPkg = noteditor.override {
    plugins = lib.genAttrs (lib.remove "core" categories) (_: {
      enable = false;
    });
  };
  fullPkg = noteditor.override {
    plugins = lib.genAttrs categories (
      c:
      lib.genAttrs (map (p: p.name) (inCategory c)) (_: {
        enable = true;
      })
    );
  };

  # Start both launchers in batch and list what loaded; fail on an error or
  # when the loaded plugins aren't `want.<session>'.
  start =
    name: pkg: want:
    # procps: the wm plugin checks its daemons with pgrep, which a real
    # session finds on the host's PATH.
    runCommand "noteditor-${name}" { nativeBuildInputs = [ pkgs.procps ]; } ''
      export HOME=$TMPDIR XDG_CONFIG_HOME=
      for session in editor wm; do
        bin=noteditor; [ $session = wm ] && bin=noteditor-wm
        ${pkg}/bin/$bin --batch --eval \
          '(princ (format "LOADED %s\n" (mapconcat (lambda (p) (alist-get (quote name) p)) noteditor-loaded-plugins " ")))' \
          > log 2>&1 || { cat log; exit 1; }
        if grep -q '^Error' log; then cat log; exit 1; fi
        got=$(sed -n 's/^LOADED //p' log)
        echo "$session: $got"
        case $session in
          editor) want="${want.editor}" ;;
          wm) want="${want.wm}" ;;
        esac
        [ "$got" = "$want" ] || { echo "want: $want"; exit 1; }
      done
      touch $out
    '';

  sessionNames =
    session:
    lib.concatMapStringsSep " " (p: p.name) (lib.filter (p: lib.elem session p.sessions) manifest);

  # One global binding per plugin that has one at startup.
  bindingCases = [
    {
      plugin = "editor";
      key = "s-j";
      command = "avy-goto-word-1";
    }
    {
      plugin = "project";
      key = "s-p";
      command = "projectile-command-map";
    }
    {
      plugin = "git";
      key = "C-x g";
      command = "magit-status";
    }
    {
      plugin = "ai";
      key = "C-c a";
      command = "aidermacs-transient-menu";
    }
  ];

  nixosEval = nixosSystem {
    system = pkgs.stdenv.hostPlatform.system;
    modules = [
      nixosModule
      {
        nixpkgs.overlays = [ overlay ];
        boot.loader.grub.enable = false;
        fileSystems."/" = {
          device = "nodev";
          fsType = "tmpfs";
        };
        system.stateVersion = "25.11";
        programs.noteditor = {
          enable = true;
          plugins.web.enable = false;
          plugins.languages.java.enable = false;
        };
      }
    ];
  };
  nixosPkg = lib.head nixosEval.config.services.displayManager.sessionPackages;
  nixosPlugins = map (p: p.name) nixosPkg.enabledPlugins;
in
{
  minimal = start "minimal" minimalPkg {
    editor = "core";
    wm = "core";
  };

  full = start "full" fullPkg {
    editor = sessionNames "editor";
    wm = sessionNames "wm";
  };

  bindings = runCommand "noteditor-bindings" { } ''
    export XDG_CONFIG_HOME=
    ${lib.concatMapStrings (c: ''
      for mode in on off; do
        export HOME=$(mktemp -d)
        mkdir -p $HOME/.config/noteditor
        [ $mode = off ] && echo "(setq noteditor-disabled-plugins '(${c.plugin}))" > $HOME/.config/noteditor/user.el
        got=$(${noteditor}/bin/noteditor --batch --eval \
          '(princ (format "BIND %S\n" (key-binding (kbd "${c.key}"))))' 2>&1 | sed -n 's/^BIND //p')
        echo "${c.plugin} $mode: ${c.key} -> $got"
        if [ $mode = on ]; then [ "$got" = "${c.command}" ] || exit 1
        else [ "$got" != "${c.command}" ] || exit 1; fi
      done
    '') bindingCases}
    # A name is the plugin first (qa on PR 13): the editor plugin alone off
    # keeps git, project, ide and ai; category:editor turns them all off; a
    # name that is neither says so once.
    probe='(princ (format "BIND %S %S\n" (key-binding (kbd "s-j")) (key-binding (kbd "C-x g"))))'
    for case in "editor:nil magit-status" "category:editor:nil nil" "nosuchplugin:avy-goto-word-1 magit-status"; do
      name=''${case%%:*}; rest=''${case#*:}
      [ "$name" = category ] && { name=category:''${rest%%:*}; rest=''${rest#*:}; }
      export HOME=$(mktemp -d)
      mkdir -p $HOME/.config/noteditor
      echo "(setq noteditor-disabled-plugins '($name))" > $HOME/.config/noteditor/user.el
      ${noteditor}/bin/noteditor --batch --eval "$probe" > log 2>&1
      got=$(sed -n 's/^BIND //p' log)
      echo "disabled ($name): s-j C-x g -> $got"
      [ "$got" = "$rest" ] || { cat log; exit 1; }
      if [ "$name" = nosuchplugin ]; then
        [ "$(grep -c "nosuchplugin, which is neither a plugin nor a category" log)" = 1 ] || { cat log; exit 1; }
      fi
    done
    touch $out
  '';

  # user.el asking for a plugin the build left out, or turning core off: one
  # message each, and startup goes on with the plugins it can load.
  runtime-messages =
    let
      noJava = noteditor.override { plugins.languages.java.enable = false; };
    in
    runCommand "noteditor-runtime-messages" { } ''
      export HOME=$TMPDIR XDG_CONFIG_HOME=
      mkdir -p $HOME/.config/noteditor
      echo "(setq noteditor-enabled-plugins '(java) noteditor-disabled-plugins '(core))" > $HOME/.config/noteditor/user.el
      ${noJava}/bin/noteditor --batch --eval \
        '(princ (format "LOADED %s\n" (mapconcat (lambda (p) (alist-get (quote name) p)) noteditor-loaded-plugins " ")))' \
        > log 2>&1 || { cat log; exit 1; }
      cat log | grep -E '^(Noteditor|LOADED|Error)'
      ! grep -q '^Error' log
      [ "$(grep -c "plugin java isn't in this build; rebuild with it enabled" log)" = 1 ]
      [ "$(grep -c "core is core and can't be turned off" log)" = 1 ]
      grep -q '^LOADED core editor project' log
      ! grep -q '^LOADED.* java' log
      touch $out
    '';

  nixos-plugins =
    assert lib.assertMsg (
      !(lib.elem "web" nixosPlugins)
    ) "noteditor: plugins.web.enable = false left web in";
    assert lib.assertMsg (
      !(lib.elem "java" nixosPlugins)
    ) "noteditor: plugins.languages.java.enable = false left java in";
    assert lib.assertMsg (lib.elem "python" nixosPlugins)
      "noteditor: turning java off took python with it";
    runCommand "noteditor-nixos-plugins" { } ''
      echo "plugins in the module's package: ${lib.concatStringsSep " " nixosPlugins}"
      touch $out
    '';
}
