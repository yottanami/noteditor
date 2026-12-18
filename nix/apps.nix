# Noteditor's default apps, in one place (ideas#1152): what each fast-dial key
# and the session start.  The package takes them as `apps' (nix/package.nix),
# the NixOS module as `programs.noteditor.apps.<name>', and the package writes
# them to apps.json, which lisp/noteditor-config.el reads; user.el can still
# override each one (`noteditor-apps').
#
# A command is a shell command string; "" means Emacs' own (see each
# description).  Every default is free software in nixpkgs.
{
  browser = {
    default = "xdg-open https://";
    key = "s-b";
    description = "Web browser. The default opens the desktop's default browser (xdg-utils).";
  };
  terminal = {
    default = "alacritty";
    key = "s-x";
    description = "Terminal emulator.";
  };
  launcher = {
    default = "";
    key = "s-d";
    description = "Application launcher. Empty: Emacs' own prompt, which runs the command typed in.";
  };
  fileManager = {
    default = "";
    key = "s-e";
    description = "File manager. Empty: Emacs' own, Dired, on the home directory.";
  };
  screenshot = {
    default = "flameshot gui";
    key = "s-s";
    description = "Screenshot tool.";
  };
  lock = {
    default = "dm-tool lock";
    key = "s-l";
    description = "Screen lock. The default asks LightDM to lock the session (dm-tool comes with LightDM, not with noteditor).";
  };
  mediaPlayer = {
    default = "xdg-open";
    key = "s-m";
    description = "Media player.";
  };
  notifications = {
    default = true;
    description = "Start the dunst notification daemon with the window manager (when none is running).";
  };
  shell = {
    default = "";
    description = "Shell for M-x shell and friends. Empty: the user's $SHELL, else bash.";
  };
}
