#!/bin/bash
# Runs inside the Ubuntu 24.04 root that tests/other-distro.sh sets up, one
# phase per call.  Phases marked "root" run under proot's fake root; the
# "alice" ones run as alice (proot -i), the only way her single-user Nix
# store is really hers there.
# shellcheck disable=SC2016  # the single-quoted commands expand as alice, not here
set -euo pipefail
step() { printf '\n== %s\n' "$*"; }
f=/usr/share/xsessions/noteditor.desktop

case $1 in
setup) # root
    step "Ubuntu: $(. /etc/os-release && echo "$PRETTY_NAME")"
    export DEBIAN_FRONTEND=noninteractive
    apt-get update -qq
    apt-get install -y -qq --no-install-recommends \
        nix-bin sudo xvfb x11-utils desktop-file-utils ca-certificates git >/dev/null
    nix --version
    step "single-user Nix for alice"
    useradd -m -s /bin/bash alice
    echo 'alice ALL=(ALL) NOPASSWD: ALL' > /etc/sudoers.d/alice
    # The store exists before alice's first nix call: Nix 2.18 otherwise
    # falls back to a store under ~/.local/share/nix/root, which needs user
    # namespaces to run anything.  `store = local' makes that an error.  (The
    # files are alice's: under proot -i she owns everything we own.)
    mkdir -p /nix/store /nix/var/nix /etc/nix
    # proot has no namespaces, so no build sandbox.
    printf 'experimental-features = nix-command flakes\nsandbox = false\nstore = local\n' > /etc/nix/nix.conf
    # Ubuntu's nix-bin puts nothing on PATH (its profile script is only a
    # doc example, and minimal images drop docs), so the user adds the
    # profile themselves, as the README says.
    echo 'export PATH="$HOME/.nix-profile/bin:$PATH"' >> /home/alice/.profile
    cp -r /src /home/alice/noteditor
    ;;

install) # alice
    step "1. nix profile install (as $(id -un))"
    nix profile install "path:$HOME/noteditor#noteditor"
    ls -l ~/.nix-profile/bin/
    step "2. noteditor in emacs --batch"
    noteditor --batch --eval '(princ (format "noteditor-batch-ok %s\n" emacs-version))' 2>&1 | tee /tmp/batch.log | tail -3
    grep -q '^noteditor-batch-ok' /tmp/batch.log
    ;;

session) # root
    step "3. sudo noteditor-install-session (as alice)"
    # Under proot, sudo can't see who called it (SUDO_USER comes out as
    # root), so --user says it; on a real system sudo sets SUDO_USER.
    sudo -u alice -H --login bash -c 'sudo "$(command -v noteditor-install-session)" --user alice'
    cat "$f"
    desktop-file-validate "$f" && echo "desktop-file-validate: ok"
    ;;

x) # alice
    step "4. the session's Exec line under Xvfb"
    exec_line=$(sed -n 's/^Exec=//p' "$f")
    echo "Exec=$exec_line"
    Xvfb :7 -screen 0 1280x800x24 -nolisten tcp > /tmp/xvfb.log 2>&1 &
    xvfb=$!
    sleep 2
    DISPLAY=:7 $exec_line > /tmp/session.log 2>&1 &
    session=$!
    stop() { kill "$session" "$xvfb" 2>/dev/null || true; wait "$session" "$xvfb" 2>/dev/null || true; }
    for i in $(seq 90); do
        id=$(DISPLAY=:7 xprop -root _NET_SUPPORTING_WM_CHECK 2>/dev/null | grep -o '0x[0-9a-f]*' || true)
        if [ -n "$id" ]; then
            name=$(DISPLAY=:7 xprop -id "$id" _NET_WM_NAME)
            echo "after $i s: check window $id: $name"
            case $name in *'"EXWM"'*) stop; exit 0 ;; esac
        fi
        sleep 1
    done
    echo "no EXWM within 90 s; the session log:"
    tail -30 /tmp/session.log
    stop
    exit 1
    ;;

uninstall) # root
    step "5. sudo noteditor-install-session --uninstall"
    sudo -u alice -H --login bash -c 'sudo "$(command -v noteditor-install-session)" --uninstall'
    [ ! -e "$f" ] && echo "gone: $f"
    step "all steps passed"
    ;;
esac
