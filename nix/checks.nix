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
      plugin = "basics";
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
          apps.terminal = "xterm";
          dunstBrowser = "firefox"; # the old name, now apps.browser
          plugins.editor.editor.enable = false; # the old name, now basics
        };
      }
    ];
  };
  nixosPkg = lib.head nixosEval.config.services.displayManager.sessionPackages;
  nixosPlugins = map (p: p.name) nixosPkg.enabledPlugins;

  # A configuration with one typo; whether it evaluates.
  evalsWith =
    extra:
    (builtins.tryEval
      (nixosSystem {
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
            }
            // extra;
          }
        ];
      }).config.system.build.toplevel.drvPath
    ).success;
  packageEvalsWith = args: (builtins.tryEval (noteditor.override args).drvPath).success;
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
    # A name is the plugin first (qa on PR 13): the basics plugin alone off
    # keeps git, project, ide and ai; editor, a category since the plugin is
    # basics (ideas#1171), turns them all off, as category:editor still does;
    # a name that is neither says so once.
    probe='(princ (format "BIND %S %S\n" (key-binding (kbd "s-j")) (key-binding (kbd "C-x g"))))'
    for case in "basics:nil magit-status" "editor:nil nil" "category:editor:nil nil" "nosuchplugin:avy-goto-word-1 magit-status"; do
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
      grep -q '^LOADED core basics project' log
      ! grep -q '^LOADED.* java' log
      touch $out
    '';

  nixos-plugins =
    assert lib.assertMsg (
      nixosPkg.apps.terminal == "xterm"
    ) "noteditor: apps.terminal didn't reach the package";
    assert lib.assertMsg (
      nixosPkg.apps.browser == "firefox"
    ) "noteditor: dunstBrowser didn't become apps.browser";
    assert lib.assertMsg (lib.any (
      w: lib.hasInfix "dunstBrowser" w
    ) nixosEval.config.warnings) "noteditor: dunstBrowser gave no deprecation warning";
    assert lib.assertMsg (
      !(lib.elem "basics" nixosPlugins)
    ) "noteditor: plugins.editor.editor.enable = false (the old name) left basics in";
    assert lib.assertMsg (lib.elem "project" nixosPlugins)
      "noteditor: the old plugins.editor.editor turned the editor category off";
    assert lib.assertMsg (lib.any (
      w: lib.hasInfix "programs.noteditor.plugins.editor" w && lib.hasInfix "renamed to `basics'" w
    ) nixosEval.config.warnings) "noteditor: plugins.editor.editor gave no rename warning";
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
      echo "apps in the module's package: terminal=${nixosPkg.apps.terminal} browser=${nixosPkg.apps.browser}"
      touch $out
    '';

  # Typos fail evaluation, in the package and in the module (ideas#1152 c7).
  # The messages name the key and the valid ones (see the PR); here, that each
  # one fails at all, and that the right spelling evaluates.
  typos =
    let
      cases = {
        "package plugins.languages.java.enabel" = packageEvalsWith {
          plugins.languages.java.enabel = false;
        };
        "package plugins.lanugages.enable" = packageEvalsWith { plugins.lanugages.enable = false; };
        "package apps.broswer" = packageEvalsWith { apps.broswer = "x"; };
        "module plugins.languages.java.enabel" = evalsWith { plugins.languages.java.enabel = false; };
        "module plugins.lanugages.enable" = evalsWith { plugins.lanugages.enable = false; };
        "module apps.broswer" = evalsWith { apps.broswer = "x"; };
      };
      fine = evalsWith {
        plugins.languages.java.enable = false;
        apps.browser = "x";
      };
      passed = lib.filterAttrs (_: ok: ok) cases;
    in
    assert lib.assertMsg fine "noteditor: correctly spelt choices don't evaluate";
    assert lib.assertMsg (
      passed == { }
    ) "noteditor: these typos evaluated: ${lib.concatStringsSep ", " (lib.attrNames passed)}";
    runCommand "noteditor-typos" { } ''
      echo "each typo fails evaluation: ${lib.concatStringsSep "; " (lib.attrNames cases)}"
      touch $out
    '';

  # A `firstOf' tool takes the first name nixpkgs has (ideas#1184): here the
  # TypeScript plugins get `typescript_5', and with a nixpkgs that has no
  # `typescript_5' (an older tree, like the one yottanix pins) they get
  # `typescript' instead of failing to evaluate.
  tool-first-of =
    let
      outs = pkg: map (t: t.outPath) pkg.runtimeTools;
      withoutTs5 = noteditor.override {
        callPackage = lib.callPackageWith (builtins.removeAttrs pkgs [ "typescript_5" ]);
      };
    in
    assert lib.assertMsg (builtins.elem pkgs.typescript_5.outPath (
      outs noteditor
    )) "noteditor: the TypeScript plugins don't use typescript_5";
    assert lib.assertMsg (
      pkgs.typescript_5.outPath == pkgs.typescript.outPath
      || !(builtins.elem pkgs.typescript.outPath (outs noteditor))
    ) "noteditor: typescript is on PATH next to typescript_5";
    assert lib.assertMsg (builtins.elem pkgs.typescript.outPath (
      outs withoutTs5
    )) "noteditor: without typescript_5, the TypeScript plugins don't fall back to typescript";
    runCommand "noteditor-tool-first-of" { } ''
      echo "typescript_5 here: ${pkgs.typescript_5.name}; without it: ${pkgs.typescript.name}"
      touch $out
    '';

  # Each fast-dial key runs the app it's set to (ideas#1152): noteditor-wm in
  # batch, each key's command run with `wm/launch' recording instead of
  # starting anything.  First with the defaults (master's apps), then with
  # user.el choosing others.
  app-keys =
    let
      probe = pkgs.writeText "app-keys.el" ''
        (require 'cl-lib)
        (let (launched)
          (cl-letf (((symbol-function 'wm/launch) (lambda (c) (push c launched)))
                    ((symbol-function 'read-shell-command) (lambda (&rest _) "typed-in"))
                    ((symbol-function 'start-process-shell-command) (lambda (_n _b c) (push (concat "prompt:" c) launched)))
                    ((symbol-function 'dired) (lambda (d) (push (concat "dired:" d) launched))))
            (dolist (k '("s-x" "s-b" "s-m" "s-s" "s-l" "s-d" "s-e"))
              (setq launched nil)
              (call-interactively (cdr (assoc (kbd k) exwm-input-global-keys)))
              (princ (format "KEY %s %s\n" k (car launched))))))
      '';
    in
    runCommand "noteditor-app-keys" { nativeBuildInputs = [ pkgs.procps ]; } ''
      export XDG_CONFIG_HOME= TERMINAL= BROWSER= MUSIC_PLAYER=
      run() {
        ${noteditor}/bin/noteditor-wm --batch -l ${probe} > log 2>&1 || { cat log; exit 1; }
        grep '^KEY' log
      }
      export HOME=$(mktemp -d)
      echo "-- defaults"; run > defaults
      cat defaults
      diff defaults - <<'EOF'
      KEY s-x alacritty
      KEY s-b xdg-open https://
      KEY s-m xdg-open
      KEY s-s flameshot gui
      KEY s-l dm-tool lock
      KEY s-d prompt:typed-in
      KEY s-e dired:~
      EOF
      export HOME=$(mktemp -d)
      mkdir -p $HOME/.config/noteditor
      cat > $HOME/.config/noteditor/user.el <<'EOF'
      (setq noteditor-apps '((terminal . "xterm") (browser . "firefox") (mediaPlayer . "mpv")
                             (screenshot . "maim") (lock . "slock") (launcher . "rofi -show drun")
                             (fileManager . "pcmanfm")))
      EOF
      echo "-- user.el"; run > chosen
      cat chosen
      diff chosen - <<'EOF'
      KEY s-x xterm
      KEY s-b firefox
      KEY s-m mpv
      KEY s-s maim
      KEY s-l slock
      KEY s-d rofi -show drun
      KEY s-e pcmanfm
      EOF
      touch $out
    '';

  # Which terminal wins (ideas#1152 c8): user.el, then an app set in Nix,
  # then $TERMINAL, then the default.  A Nix app left at its default doesn't
  # count as set.
  app-precedence =
    let
      kitty = noteditor.override { apps.terminal = "kitty"; };
      probe = ''(princ (format "TERMINAL %s\n" (noteditor-app (quote terminal))))'';
    in
    runCommand "noteditor-app-precedence" { } ''
      export XDG_CONFIG_HOME=
      t() {   # t <label> <package> <$TERMINAL> <user.el terminal or -> <want>
        export HOME=$(mktemp -d)
        if [ "$4" != - ]; then
          mkdir -p $HOME/.config/noteditor
          echo "(setq noteditor-apps '((terminal . \"$4\")))" > $HOME/.config/noteditor/user.el
        fi
        got=$(TERMINAL="$3" $2/bin/noteditor --batch --eval '${probe}' 2>&1 | sed -n 's/^TERMINAL //p')
        echo "$1: $got"
        [ "$got" = "$5" ] || exit 1
      }
      t "default"                          ${noteditor} ""     -     alacritty
      t "\$TERMINAL, Nix unset"            ${noteditor} foot   -     foot
      t "Nix set, \$TERMINAL too"          ${kitty}     foot   -     kitty
      t "Nix set, no \$TERMINAL"           ${kitty}     ""     -     kitty
      t "user.el over Nix and \$TERMINAL"  ${kitty}     foot   xterm xterm
      touch $out
    '';

  # Starting is quiet (ideas#1158): a user.el without a lexical-binding
  # cookie, as people write them, gives no warning on Emacs 31, and no
  # plugin warns about obsolete macros.  Both sessions, every plugin on.
  quiet-start = runCommand "noteditor-quiet-start" { nativeBuildInputs = [ pkgs.procps ]; } ''
    export HOME=$(mktemp -d) XDG_CONFIG_HOME=
    mkdir -p $HOME/.config/noteditor
    echo '(setq noteditor-test-user-marker "loaded")' > $HOME/.config/noteditor/user.el
    for bin in noteditor noteditor-wm; do
      ${noteditor}/bin/$bin --batch --eval '(princ (format "MARK %s WARNINGS %S\n" (bound-and-true-p noteditor-test-user-marker) (and (get-buffer "*Warnings*") (with-current-buffer "*Warnings*" (buffer-string)))))' > log 2>&1 || { cat log; exit 1; }
      echo "$bin: $(grep '^MARK' log)"
      grep -qx 'MARK loaded WARNINGS nil' log || { cat log; exit 1; }
      if grep -nE 'lexical-binding. cookie|is an obsolete (macro|function)' log; then exit 1; fi
    done
    touch $out
  '';

  # Which languages get LSP follows noteditor-devel-languages, nix included
  # (ideas#1160): by default nix-mode gets lsp-deferred; with '(python) it
  # gets none and Python keeps its own; with the nix plugin off, a nix left
  # in the list is no error.
  languages =
    let
      probe = ''(princ (format "PROBE nix=%s plain=%s python=%s\n" (and (boundp (quote nix-mode-hook)) (memq (quote lsp-deferred) nix-mode-hook) t) (and (boundp (quote nix-mode-hook)) (memq (quote lsp) nix-mode-hook) t) (and (boundp (quote python-mode-hook)) (memq (quote lsp-deferred) python-mode-hook) t)))'';
    in
    runCommand "noteditor-languages" { nativeBuildInputs = [ pkgs.procps ]; } ''
      export XDG_CONFIG_HOME=
      t() {   # t <label> <user.el or -> <want>
        export HOME=$(mktemp -d)
        if [ "$2" != - ]; then mkdir -p $HOME/.config/noteditor; echo "$2" > $HOME/.config/noteditor/user.el; fi
        ${noteditor}/bin/noteditor --batch --eval '${probe}' > log 2>&1 || { cat log; exit 1; }
        got=$(sed -n 's/^PROBE //p' log)
        echo "$1: $got"
        [ "$got" = "$3" ] || { cat log; exit 1; }
        if grep -n 'Error\|error:' log; then exit 1; fi
      }
      t "default" - "nix=t plain=nil python=t"
      t "only python" "(setq noteditor-devel-languages '(python))" "nix=nil plain=nil python=t"
      t "nix plugin off, nix listed" "(setq noteditor-disabled-plugins '(nix) noteditor-devel-languages '(python nix))" "nix=nil plain=nil python=t"
      touch $out
    '';

  # The window-manager theme's text and syntax colours reach WCAG 4.5:1 on
  # its orange, and it's still orange with a black footer (ideas#1161).
  # nix/wm-contrast.el runs on a real graphical frame (one Xvfb), so Emacs
  # resolves every face itself, prints each ratio and exits 1 on a failure.
  wm-contrast =
    runCommand "noteditor-wm-contrast"
      {
        nativeBuildInputs = [
          pkgs.procps
          pkgs.xvfb
        ];
      }
      ''
        export HOME=$(mktemp -d) XDG_CONFIG_HOME=
        # One X server for the whole check, used only once it says it's ready
        # (-displayfd writes the display number when it accepts clients).
        # A fresh xvfb-run per case raced its server's start and sometimes
        # lost on a busy builder ("Cannot connect to X server").
        Xvfb -displayfd 3 -screen 0 1280x800x24 -nolisten tcp -noreset 3> display &
        xvfb=$!
        trap 'kill $xvfb 2>/dev/null || true' EXIT
        for i in $(seq 100); do [ -s display ] && break; sleep 0.2; done
        [ -s display ] || { echo "Xvfb didn't start"; exit 1; }
        export DISPLAY=:$(cat display)
        ${noteditor}/bin/noteditor-wm -l ${./wm-contrast.el} > log 2>&1 || { cat log; exit 1; }
        grep -E ':1|^background|^footer|^every' log
        touch $out
      '';

  # The check catches what it's for (ideas#1161, qa's cases): the theme with
  # one face's line dropped, master's theme and a grey prompt must each fail,
  # naming the face; region is measured on its own background.
  wm-contrast-selftest =
    runCommand "noteditor-wm-contrast-selftest"
      {
        nativeBuildInputs = [
          pkgs.procps
          pkgs.xvfb
        ];
      }
      ''
        export HOME=$(mktemp -d) XDG_CONFIG_HOME=
        # One X server for the whole check, used only once it says it's ready
        # (-displayfd writes the display number when it accepts clients).
        # A fresh xvfb-run per case raced its server's start and sometimes
        # lost on a busy builder ("Cannot connect to X server").
        Xvfb -displayfd 3 -screen 0 1280x800x24 -nolisten tcp -noreset 3> display &
        xvfb=$!
        trap 'kill $xvfb 2>/dev/null || true' EXIT
        for i in $(seq 100); do [ -s display ] && break; sleep 0.2; done
        [ -s display ] || { echo "Xvfb didn't start"; exit 1; }
        export DISPLAY=:$(cat display)
        expect_fail() {   # expect_fail <case file> <face that must be named>
          if WM_CONTRAST_PRELUDE=$1 ${noteditor}/bin/noteditor-wm -l ${./wm-contrast.el} > log 2>&1; then
            echo "$1: the check passed, it should have failed"; cat log; exit 1
          fi
          grep -q "^below .*$2" log || { echo "$1: $2 isn't named"; cat log; exit 1; }
          echo "$(basename $1): fails, naming $2: $(grep "^$2 " log | tr -s ' ')"
        }
        expect_fail ${./wm-contrast-cases/type-face-dropped.el} font-lock-type-face
        expect_fail ${./wm-contrast-cases/master-theme.el} font-lock-comment-face
        expect_fail ${./wm-contrast-cases/grey-prompt.el} minibuffer-prompt
        ${noteditor}/bin/noteditor-wm -l ${./wm-contrast.el} > log 2>&1 || true
        grep -q '^region .* on #8ED3FF' log || { echo "region isn't measured on #8ED3FF"; cat log; exit 1; }
        echo "region: $(grep '^region' log | tr -s ' ')"
        touch $out
      '';

  # The launcher's tool directories survive exec-path-from-shell (ideas#1170):
  # with a login shell whose PATH has none of the tools but adds its own
  # qa-bin, nixd still resolves to the launcher's store path, the tool
  # directories come first in the launcher's order, qa-bin is there too, and
  # nothing is listed twice.  With exec-path-from-shell's variables off in
  # user.el, PATH is the launcher's as is.
  tool-path =
    let
      probe = ''(let* ((tools (split-string (or (getenv "NOTEDITOR_TOOL_PATH") "") ":" t)) (path (split-string (getenv "PATH") ":" t)) (norm (lambda (d) (directory-file-name d))) (ep (mapcar norm exec-path))) (princ (format "PROBE nixd=%s\nPROBE path=%s\nPROBE front=%s qabin=%s/%s dups=%s\n" (executable-find "nixd") (getenv "PATH") (and (equal (seq-take path (length tools)) tools) (equal (seq-take ep (length tools)) (mapcar norm tools))) (and (member (expand-file-name "~/qa-bin") path) t) (and (member (expand-file-name "~/qa-bin") ep) t) (/= (length ep) (length (delete-dups (copy-sequence ep)))))))'';
    in
    runCommand "noteditor-tool-path" { nativeBuildInputs = [ pkgs.procps ]; } ''
      export XDG_CONFIG_HOME=
      run() {   # run <user.el or ->
        export HOME=$(mktemp -d) SHELL=${pkgs.bash}/bin/bash
        mkdir -p $HOME/qa-bin
        # The login shell's PATH: no tools, plus a directory of its own.
        echo "export PATH=$HOME/qa-bin:${pkgs.coreutils}/bin" > $HOME/.bash_profile
        if [ "$1" != - ]; then mkdir -p $HOME/.config/noteditor; echo "$1" > $HOME/.config/noteditor/user.el; fi
        PATH=${pkgs.coreutils}/bin ${noteditor}/bin/noteditor --batch --eval '${probe}' > log 2>&1 || { cat log; exit 1; }
        if grep -n 'Error\|error:' log; then exit 1; fi
      }
      want() { grep -qxF "PROBE $1" log || { echo "want: $1"; grep '^PROBE' log; exit 1; }; }

      run -
      grep '^PROBE' log
      want "nixd=${pkgs.nixd}/bin/nixd"
      want "front=t qabin=t/t dups=nil"

      run "(setq exec-path-from-shell-variables nil)"
      grep '^PROBE' log
      want "nixd=${pkgs.nixd}/bin/nixd"
      grep -q "^PROBE path=.*:${pkgs.coreutils}/bin$" log || { echo "PATH isn't the launcher's"; exit 1; }
      touch $out
    '';

  # A name in noteditor-disabled-plugins means one set of plugins (ideas#1171):
  # no plugin is named like a category with other plugins in it, as the
  # editor plugin was.  A category's only plugin may share its name (core,
  # web, wm, theme, org): there the plugin and the category are the same set.
  names =
    let
      clashes = lib.filter (
        p:
        lib.elem p.name categories
        && lib.length (inCategory p.name) + (if p.category == p.name then 0 else 1) > 1
      ) manifest;
    in
    runCommand "noteditor-names" { } (
      if clashes == [ ] then
        ''
          echo "plugins: ${lib.concatMapStringsSep " " (p: p.name) manifest}"
          echo "categories: ${lib.concatStringsSep " " categories}"
          echo "no plugin is named like a category with other plugins in it"
          touch $out
        ''
      else
        ''
          echo "plugins named like a category with other plugins in it: ${
            lib.concatMapStringsSep ", " (p: "${p.name} (in ${p.category})") clashes
          }"
          exit 1
        ''
    );

  # Every plugin has an entry in the README's Plugins section (ideas#1172),
  # a "**** <name>" heading, so a new plugin can't skip it.
  readme-plugins = runCommand "noteditor-readme-plugins" { } ''
    awk '/^\*\* Plugins$/ { on = 1; next } /^\*\* / { on = 0 } on' ${../README.org} > section
    [ -s section ] || { echo "README.org has no ** Plugins section"; exit 1; }
    missing=
    for p in ${lib.concatMapStringsSep " " (p: p.name) manifest}; do
      grep -qxF "**** $p" section || missing="$missing $p"
    done
    [ -z "$missing" ] || { echo "plugins with no entry in README.org's Plugins section:$missing"; exit 1; }
    echo "README.org's Plugins section has an entry for every plugin: ${
      lib.concatMapStringsSep " " (p: p.name) manifest
    }"
    touch $out
  '';

  # Global modes a plugin turns on in `:config' are on after startup
  # (ideas#1174): pkg/use defers, so each needs something that loads it.
  # which-key, company and yasnippet at startup, company-box with company,
  # dap-mode with lsp-mode (which loads when a language server starts).  With
  # company's popup open, TAB after `def' expands the snippet and TAB after
  # anything else still completes (qa on PR 26).  nix/startup-modes.el probes.
  startup-modes = runCommand "noteditor-startup-modes" { nativeBuildInputs = [ pkgs.procps ]; } ''
    export HOME=$(mktemp -d) XDG_CONFIG_HOME=
    ${noteditor}/bin/noteditor --batch -l ${./startup-modes.el} > log 2>&1 || { cat log; exit 1; }
    grep -E '^(MODES|TAB|LSP)' log
    want() { grep -qxF "$1" log || { echo "want: $1"; exit 1; }; }
    want 'MODES which-key=t company=t company-box=t yas=t'
    want 'TAB def popup=t -> def methodname(self, arg):'
    want 'TAB defi popup=t -> define_x'
    want 'LSP dap-mode=t dap-auto=t'
    touch $out
  '';

  # The TypeScript and Java servers can start (ideas#1175): tsserver (from
  # TypeScript 5; 7 has none) and the jdtls launcher are on the launcher's
  # PATH, jdtls gets a Java it accepts (25), and its configuration and
  # workspace are writable, under the XDG cache.  nix/language-tools.el probes.
  language-tools = runCommand "noteditor-language-tools" { nativeBuildInputs = [ pkgs.procps ]; } ''
    export HOME=$(mktemp -d) XDG_CONFIG_HOME= XDG_CACHE_HOME=
    ${noteditor}/bin/noteditor --batch -l ${./language-tools.el} > log 2>&1 || { cat log; exit 1; }
    grep -E '^(TOOL|JDTLS-JAVA|DIR)' log
    for want in 'TOOL tsserver=t' 'TOOL jdtls=t' 'JDTLS-JAVA 25+=t' \
                'DIR -configuration in-cache=t writable=t' 'DIR -data in-cache=t writable=t'; do
      grep -qxF "$want" log || { echo "want: $want"; exit 1; }
    done
    touch $out
  '';

  # Line numbers in file and text buffers opened after startup, not in
  # special buffers; s-g closes the s-w prompt (whose keymap swallows global
  # keys) and any other prompt (ideas#1176).  The live checks are in the PR.
  editing-keys =
    let
      lines = ''(dolist (f (quote ("a.py" "b.org"))) (with-current-buffer (find-file-noselect (expand-file-name f (make-temp-file "ln" t))) (princ (format "LINES %s=%s\n" f (and (bound-and-true-p display-line-numbers-mode) t))))) (with-current-buffer "*Messages*" (princ (format "LINES messages=%s\n" (and (bound-and-true-p display-line-numbers-mode) t))))'';
      keys = ''(princ (format "SG global=%s switch-prompt=%s\n" (cdr (assoc (kbd "s-g") exwm-input-global-keys)) (lookup-key exwm-workspace-switch-map (kbd "s-g"))))'';
    in
    runCommand "noteditor-editing-keys" { nativeBuildInputs = [ pkgs.procps ]; } ''
      export HOME=$(mktemp -d) XDG_CONFIG_HOME=
      ${noteditor}/bin/noteditor --batch --eval '(progn ${lines})' > log 2>&1 || { cat log; exit 1; }
      ${noteditor}/bin/noteditor-wm --batch --eval '${keys}' >> log 2>&1 || { cat log; exit 1; }
      grep -E '^(LINES|SG)' log
      for want in 'LINES a.py=t' 'LINES b.org=t' 'LINES messages=nil' 'SG global=wm/quit switch-prompt=wm/abort-prompt'; do
        grep -qxF "$want" log || { echo "want: $want"; exit 1; }
      done
      touch $out
    '';
}
