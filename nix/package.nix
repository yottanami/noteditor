# The noteditor package: the elisp tree plus `noteditor` (editor) and
# `noteditor-wm` (window manager) launchers, with every runtime tool wired
# in via the wrapper's PATH.  No absolute paths, no runtime downloads.
{
  lib,
  pkgs,
  stdenvNoCC,
  makeWrapper,
  noteditorEmacs,

  # The plugin manifest: the runtime tools and the launchers' environment
  # come from it (ideas#1150), as does plugins.json, which Emacs reads.
  plugins ? import ./plugins.nix,

  # Extra runtime tools the user can append, e.g. a browser or media player
  # that is unfree or not in nixpkgs (brave, plexamp).
  # Kept out of the default closure so the package stays free.
  extraRuntimeInputs ? [ ],

  version ? "0.2.4",
}:

let
  # A manifest tool to its package: a nixpkgs attribute name (a dotted name is
  # an attribute path), or { withPackages = "python3"; packages = [ ... ]; }
  # for an interpreter with its modules.
  tool =
    spec:
    if builtins.isAttrs spec then
      pkgs.${spec.withPackages}.withPackages (ps: map (m: ps.${m}) spec.packages)
    else
      lib.attrByPath (lib.splitString "." spec)
        (throw "noteditor: plugin manifest names tool `${spec}', which nixpkgs doesn't have")
        pkgs;

  runtimeTools = map tool (lib.unique (lib.concatMap (p: p.tools) plugins)) ++ extraRuntimeInputs;

  binPath = lib.makeBinPath runtimeTools;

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
    ) plugins
  );

  pluginsJSON = builtins.toJSON plugins;
in
stdenvNoCC.mkDerivation (finalAttrs: {
  pname = "noteditor";
  inherit version;

  src = lib.cleanSource ../.;

  nativeBuildInputs = [ makeWrapper ];

  inherit pluginsJSON;
  passAsFile = [ "pluginsJSON" ];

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

    # -q skips the user's personal init; site files are kept because the
    # Nix Emacs relies on them to activate its packages and set native-comp
    # and exec paths.
    commonFlags="--name Noteditor -q --no-splash --title Noteditor -l $home/lisp/noteditor-config.el"

    makeWrapper ${noteditorEmacs}/bin/emacs $out/bin/noteditor \
      --set NOTEDITOR_HOME "$home" \
      --set NOTEDITOR_NIX true \
      --set NOTEDITOR_WM false \
      --set NOTEDITOR_PLUGINS "$home/plugins.json" \
      ${envFlags} \
      --prefix PATH : ${binPath} \
      --add-flags "$commonFlags"

    makeWrapper ${noteditorEmacs}/bin/emacs $out/bin/noteditor-wm \
      --set NOTEDITOR_HOME "$home" \
      --set NOTEDITOR_NIX true \
      --set NOTEDITOR_WM true \
      --set-default XDG_CURRENT_DESKTOP noteditor \
      --set NOTEDITOR_PLUGINS "$home/plugins.json" \
      ${envFlags} \
      --prefix PATH : ${binPath} \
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

    # Icon for the desktop entries.
    install -Dm644 share/images/logo.svg \
      $out/share/icons/hicolor/scalable/apps/noteditor.svg

    runHook postInstall
  '';

  # Lets `services.displayManager.sessionPackages = [ noteditor ]` expose
  # noteditor as a selectable login session, the way every other WM is.
  passthru = {
    providedSessions = [ "noteditor" ];
    inherit plugins runtimeTools;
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
    # Not using lib.maintainers.<name> here since this package isn't (and
    # per the project's own nixpkgs-upstream feasibility review, currently
    # isn't planned to be) submitted to nixpkgs, so there's no entry in
    # nixpkgs' maintainer-list.nix to reference.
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
