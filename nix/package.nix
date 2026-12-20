# The noteditor package: the elisp tree plus `noteditor` (editor) and
# `noteditor-wm` (window manager) launchers, with every runtime tool wired
# in via the wrapper's PATH.  No absolute paths, no runtime downloads.
#
# This file is the one that goes into nixpkgs as
# pkgs/by-name/no/noteditor/package.nix (ideas#1144), with the files it
# imports next to it: plugins.nix, choices.nix, apps.nix, emacs.nix and
# session-test.nix.  It takes only nixpkgs' own arguments; the flake
# overrides `src' with the working tree.
{
  lib,
  stdenvNoCC,
  makeWrapper,
  fetchFromGitHub,
  callPackage,
  testers,

  # The plugin manifest: the Emacs packages, the runtime tools and the
  # launchers' environment come from it (ideas#1150), as does plugins.json,
  # which Emacs reads.
  manifest ? import ./plugins.nix,

  # Which plugins to build in, by category and plugin (ideas#1151), e.g.
  #   { web.enable = false; languages.java.enable = false; }
  # See nix/choices.nix.  A plugin left out isn't in the closure at all.
  plugins ? { },

  # Default apps, by name (ideas#1152), e.g. { browser = lib.getExe firefox; }.
  # See nix/apps.nix for the names and defaults.
  apps ? { },

  # Extra runtime tools the user can append, e.g. a browser or media player
  # that is unfree or not in nixpkgs (brave, plexamp).
  # Kept out of the default closure so the package stays free.
  extraRuntimeInputs ? [ ],

}:

let
  resolved = import ./choices.nix {
    inherit lib manifest;
    choices = plugins;
  };
  enabledPlugins = lib.filter (p: p.enabled) resolved;

  # The apps: nix/apps.nix's defaults under the given ones.  An unknown name
  # is an error listing the known ones (ideas#1152 c7).
  appSpecs = import ./apps.nix;
  appValues =
    lib.mapAttrs (
      name: v:
      if appSpecs ? ${name} then
        v
      else
        throw "noteditor: apps names `${name}'; the apps are ${lib.concatStringsSep ", " (lib.attrNames appSpecs)}"
    ) apps
    // { };
  appsResolved = builtins.deepSeq appValues (
    lib.mapAttrs (name: spec: appValues.${name} or spec.default) appSpecs
  );
  # Set apart from defaults (ideas#1152 c8): user.el, then an app set here,
  # then $TERMINAL and the like, then the default.  So only apps the caller
  # gave count as set.
  appsJSON = builtins.toJSON {
    set = builtins.deepSeq appValues appValues;
    defaults = lib.mapAttrs (_: spec: spec.default) appSpecs;
  };

  # An Emacs with the enabled plugins' packages only.
  noteditorEmacs = callPackage ./emacs.nix { plugins = enabledPlugins; };

  # A nixpkgs package by attribute name (a dotted name is an attribute path),
  # through callPackage, since the package takes no `pkgs'.  `orElse' is what
  # a name nixpkgs doesn't have gives.
  lookup =
    name: orElse:
    let
      path = lib.splitString "." name;
      top = lib.head path;
    in
    lib.attrByPath path orElse (
      callPackage (lib.setFunctionArgs (args: lib.optionalAttrs (args ? ${top}) { ${top} = args.${top}; })
        {
          ${top} = true;
        }
      ) { }
    );

  # A name nixpkgs doesn't have stops evaluation with it.
  pkg =
    name:
    lookup name (throw "noteditor: plugin manifest names tool `${name}', which nixpkgs doesn't have");

  # A manifest tool to its package: a nixpkgs attribute name (a dotted name is
  # an attribute path), { withPackages = "python3"; packages = [ ... ]; } for
  # an interpreter with its modules, or { firstOf = [ ... ]; } for the first
  # of several names that this nixpkgs has (ideas#1184: an older nixpkgs has
  # no `typescript_5').
  tool =
    spec:
    if builtins.isAttrs spec && spec ? firstOf then
      lib.foldr (name: rest: lookup name rest) (throw "noteditor: plugin manifest names tools ${
        lib.concatMapStringsSep " or " (n: "`${n}'") spec.firstOf
      }, which nixpkgs has none of") spec.firstOf
    else if builtins.isAttrs spec then
      (pkg spec.withPackages).withPackages (ps: map (m: ps.${m}) spec.packages)
    else
      pkg spec;

  runtimeTools =
    map tool (lib.unique (lib.concatMap (p: p.tools) enabledPlugins)) ++ extraRuntimeInputs;

  binPath = lib.makeBinPath runtimeTools;
  # A build with no tools (only core) adds nothing to PATH: makeWrapper
  # refuses an empty --prefix.
  # NOTEDITOR_TOOL_PATH names the same directories, so the basics plugin can
  # put them back in front after exec-path-from-shell swaps in the login
  # shell's PATH (ideas#1170).
  pathFlag = lib.optionalString (
    runtimeTools != [ ]
  ) "--prefix PATH : ${binPath} --set NOTEDITOR_TOOL_PATH ${binPath}";

  # Launcher environment the plugins ask for, as makeWrapper flags.
  envFlags = lib.concatStrings (
    lib.concatMap (
      p:
      lib.mapAttrsToList (
        name: v:
        " --set ${name} ${
           lib.escapeShellArg ("${tool v.tool}" + lib.optionalString (v ? path) "/${v.path}")
         }"
      ) p.env
    ) enabledPlugins
  );

  # Every plugin, with `built' saying whether this build has it, so Emacs can
  # tell a plugin that was left out from one that doesn't exist.
  pluginsJSON = builtins.toJSON (
    map (p: builtins.removeAttrs p [ "enabled" ] // { built = p.enabled; }) resolved
  );
in
stdenvNoCC.mkDerivation (finalAttrs: {
  pname = "noteditor";
  version = "0.3.0";

  # The release tag.  The flake builds the working tree instead (flake.nix
  # sets src); this is the source a nixpkgs package fetches.
  src = fetchFromGitHub {
    owner = "yottanami";
    repo = "noteditor";
    tag = "v${finalAttrs.version}";
    hash = "sha256-VvfhMmnq8BsMpILSFXAKeDtUZVrvRyeGfcQ5G1tvsOQ=";
  };

  nativeBuildInputs = [ makeWrapper ];

  inherit pluginsJSON appsJSON;
  passAsFile = [
    "pluginsJSON"
    "appsJSON"
  ];

  dontConfigure = true;
  dontBuild = true;

  installPhase = ''
    runHook preInstall

    # The elisp tree and share/ go to one prefix, laid out as in the repo, so
    # plugins find their assets by the same relative paths (theme ->
    # ../../../share/images).
    home=$out/share/noteditor
    mkdir -p "$home"
    cp -r lisp share "$home/"

    # The plugin manifest, for Emacs (lisp/noteditor-config.el) to read.
    cp "$pluginsJSONPath" "$home/plugins.json"
    # The default apps, for Emacs too (ideas#1152).
    cp "$appsJSONPath" "$home/apps.json"

    # -q skips the user's personal init; site files are kept because the
    # Nix Emacs relies on them to activate its packages and set native-comp
    # and exec paths.
    commonFlags="--name Noteditor -q --no-splash --title Noteditor -l $home/lisp/noteditor-config.el"

    makeWrapper ${noteditorEmacs}/bin/emacs $out/bin/noteditor \
      --set NOTEDITOR_HOME "$home" \
      --set NOTEDITOR_NIX true \
      --set NOTEDITOR_WM false \
      --set NOTEDITOR_PLUGINS "$home/plugins.json" \
      --set NOTEDITOR_APPS "$home/apps.json" \
      ${envFlags} \
      ${pathFlag} \
      --add-flags "$commonFlags"

    makeWrapper ${noteditorEmacs}/bin/emacs $out/bin/noteditor-wm \
      --set NOTEDITOR_HOME "$home" \
      --set NOTEDITOR_NIX true \
      --set NOTEDITOR_WM true \
      --set-default XDG_CURRENT_DESKTOP noteditor \
      --set NOTEDITOR_PLUGINS "$home/plugins.json" \
      --set NOTEDITOR_APPS "$home/apps.json" \
      ${envFlags} \
      ${pathFlag} \
      --add-flags "$commonFlags"

    # Desktop + session entries, with the @bindir@ placeholder resolved to
    # the store wrappers.
    install -Dm644 share/applications/noteditor.desktop \
      $out/share/applications/noteditor.desktop
    install -Dm644 share/xsessions/noteditor.desktop \
      $out/share/xsessions/noteditor.desktop
    substituteInPlace \
      $out/share/applications/noteditor.desktop \
      $out/share/xsessions/noteditor.desktop \
      --replace-fail '@bindir@' "$out/bin"

    # The session installer for other distributions (ideas#1153).  Its
    # template is the session file as copied above, @bindir@ unresolved.
    install -Dm755 share/noteditor/noteditor-install-session $out/bin/noteditor-install-session
    substituteInPlace $out/bin/noteditor-install-session \
      --replace-fail '@template@' "$home/share/xsessions/noteditor.desktop"
    patchShebangs $out/bin/noteditor-install-session

    # Icon for the desktop entries.
    install -Dm644 share/images/logo.svg \
      $out/share/icons/hicolor/scalable/apps/noteditor.svg

    runHook postInstall
  '';

  # Lets `services.displayManager.sessionPackages = [ noteditor ]` expose
  # noteditor as a selectable login session, the way every other WM is.
  passthru = {
    providedSessions = [ "noteditor" ];
    inherit runtimeTools enabledPlugins;
    apps = appsResolved;
    manifest = resolved;
    emacs = noteditorEmacs;
    # Boots a NixOS VM into the session (ideas#1145).
    tests.session = import ./session-test.nix {
      inherit testers;
      package = finalAttrs.finalPackage;
    };
  };

  meta = {
    description = "Emacs-based IDE and EXWM window manager distribution";
    longDescription = ''
      noteditor is an all-in-one window manager and text editor built on
      Emacs and EXWM.  It runs either as a normal IDE (`noteditor`) or as a
      full X window manager session (`noteditor-wm`).
    '';
    homepage = "https://github.com/yottanami/noteditor";
    license = lib.licenses.gpl3Plus;
    platforms = lib.platforms.linux;
    mainProgram = "noteditor";
    # Inline until nixpkgs' maintainer-list.nix has the entry; then
    # lib.maintainers.yottanami.
    maintainers = [
      {
        name = "Behnam Khanbeigi";
        email = "yottanami@gnu.org";
        github = "yottanami";
        githubId = 54559;
      }
    ];
  };
})
