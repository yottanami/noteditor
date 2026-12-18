# Boots into the noteditor session the way a nixpkgs user sets it up
# (ideas#1145): X, a display manager and auto-login, with only
# services.displayManager.sessionPackages and defaultSession, no noteditor
# module.  Passes once, within 180 s of boot, the auto-logged-in user runs
# an emacs with NOTEDITOR_WM=true and EXWM owns the root window
# (_NET_WM_NAME "EXWM" on its _NET_SUPPORTING_WM_CHECK window).  Keeps one
# screenshot, session.png, in the output: 1280x800, the editor with one of
# noteditor's own source files open.  It's the README's screenshot
# (share/images/screenshot.png, ideas#1143); regenerate it with
#   nix build .#checks.x86_64-linux.session && cp result/session.png share/images/screenshot.png
#
# The package's passthru.tests.session; in nixpkgs it can stay here, next to
# package.nix, or move to nixos/tests/noteditor.nix.
{
  testers,
  package,
  # Seconds from boot.  180 with KVM; under plain QEMU emulation (no
  # /dev/kvm) the guest alone takes longer than that to boot.
  deadline ? 180,
}:

testers.runNixOSTest {
  name = "noteditor-session";
  # For the screenshot only: wait until the splash is readable.
  enableOCR = true;
  meta.maintainers = package.meta.maintainers;

  nodes.machine =
    { pkgs, ... }:
    {
      users.users.alice = {
        isNormalUser = true;
        password = "alice";
      };
      services.xserver.enable = true;
      services.xserver.displayManager.lightdm.enable = true;
      # No screen blanking: under plain QEMU emulation the boot alone can pass
      # X's 600 s idle default, and the screenshot came out black.
      services.xserver.serverFlagsSection = ''
        Option "BlankTime" "0"
        Option "StandbyTime" "0"
        Option "SuspendTime" "0"
        Option "OffTime" "0"
      '';
      services.displayManager = {
        sessionPackages = [ package ];
        defaultSession = "noteditor";
        autoLogin = {
          enable = true;
          user = "alice";
        };
      };
      environment.systemPackages = [ pkgs.xprop ];
      virtualisation.resolution = {
        x = 1280;
        y = 800;
      };
      # For the screenshot: alice's user.el opens a source file at startup,
      # noteditor's own entry point, from the package, scrolled past the
      # licence header to the code, so the README image shows code rather
      # than a screen of comments (ideas#1143).
      systemd.tmpfiles.rules = [
        "d /home/alice/.config 0755 alice users -"
        "d /home/alice/.config/noteditor 0755 alice users -"
        "L+ /home/alice/.config/noteditor/user.el - - - - ${pkgs.writeText "user.el" ''
          ;;; user.el -*- lexical-binding: t; -*-
          (add-hook 'emacs-startup-hook
                    (lambda ()
                      (find-file (expand-file-name "lisp/noteditor-config.el" (getenv "NOTEDITOR_HOME")))
                      (when (re-search-forward "^(defun noteditor-config-home" nil t)
                        (beginning-of-line)
                        (set-window-start (selected-window) (point)))))
        ''}"
      ];
      virtualisation.memorySize = 2048;
    };

  testScript = ''
    import time

    start = time.monotonic()
    machine.start()

    def as_alice(cmd):
        return f"su - alice -c 'DISPLAY=:0 XAUTHORITY=/home/alice/.Xauthority {cmd}'"

    # An emacs of alice's with NOTEDITOR_WM=true in its environment.
    def wm_emacs(_):
        status, _ = machine.execute(
            "for p in $(pgrep -u alice emacs); do "
            "tr '\\0' '\\n' < /proc/$p/environ | grep -qx NOTEDITOR_WM=true && exit 0; "
            "done; exit 1"
        )
        return status == 0

    # EXWM owns the root window.
    def exwm(_):
        status, out = machine.execute(as_alice("xprop -root _NET_SUPPORTING_WM_CHECK"))
        if status != 0 or "window id" not in out:
            return False
        wid = out.split()[-1]
        status, out = machine.execute(as_alice(f"xprop -id {wid} _NET_WM_NAME"))
        return status == 0 and '"EXWM"' in out

    left = lambda: max(1, int(${toString deadline} - (time.monotonic() - start)))
    with subtest("an emacs runs as alice with NOTEDITOR_WM=true"):
        retry(wm_emacs, timeout_seconds=left())
    with subtest("EXWM owns the root window"):
        retry(exwm, timeout_seconds=left())
    print(f"noteditor session up {time.monotonic() - start:.0f} s after boot")

    # The screenshot once Emacs has drawn the source file (OCR finds its first
    # line), so it shows the session rather than a frame still being set up.
    # Not a pass condition: after 300 s it's taken anyway.
    try:
        machine.wait_for_text("noteditor-config-home", timeout=300)
    except Exception:
        print("the source file isn't on screen yet; taking the screenshot anyway")
    machine.screenshot("session")
  '';
}
