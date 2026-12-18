#!/usr/bin/env bash
# noteditor on a non-NixOS system (ideas#1153): Ubuntu 24.04 with
# single-user Nix, the way someone on Ubuntu would set it up.
#
#   tests/other-distro.sh [work dir]
#
# Needs only Nix on the host, and no root: Ubuntu's own base root filesystem
# runs under proot (no namespaces), so it works in a container too.  Nix
# inside is Ubuntu's nix-bin package, single-user (no daemon), owned by a
# normal user, alice: her steps run as her (proot -i), the root ones under
# proot's fake root.  Steps, each printed as it starts:
#   1. nix profile install of this tree's flake
#   2. noteditor starts in emacs --batch
#   3. sudo noteditor-install-session writes the session file;
#      desktop-file-validate passes on it
#   4. its Exec line under Xvfb brings up EXWM (_NET_WM_NAME "EXWM" on the
#      _NET_SUPPORTING_WM_CHECK window)
#   5. --uninstall removes the file
# Exits non-zero at the first step that fails.  It downloads Ubuntu's base
# (about 30 MB) and noteditor's closure from cache.nixos.org (a few GB).
set -euo pipefail

ROOT=$(cd "$(dirname "$0")/.." && pwd)
WORK=$(realpath -m "${1:-${TMPDIR:-/tmp}/noteditor-other-distro}")
TAR=ubuntu-base-24.04.5-base-amd64.tar.gz
SHA=e77b6f10c2590cef872b33ee9f635a0e3fd1f57fb074c0e52b5c7f56147a0c86
PROOT=$(nix build --no-link --print-out-paths nixpkgs#proot)/bin/proot

mkdir -p "$WORK"
cd "$WORK"
[ -f "$TAR" ] || curl -fL -o "$TAR" "https://cdimage.ubuntu.com/ubuntu-base/releases/24.04/release/$TAR"
echo "$SHA  $TAR" | sha256sum -c -

# A fresh root every run.  proot leaves files it couldn't really chmod
# unreadable to rm, so make them writable first.
[ -d rootfs ] && chmod -R u+rwX rootfs && rm -rf rootfs
mkdir rootfs
tar -xzf "$TAR" -C rootfs --exclude='./dev/*'
cp /etc/resolv.conf rootfs/etc/resolv.conf

# The flake under test: the tracked files of this tree, as they are now.
mkdir rootfs/src
(cd "$ROOT" && git ls-files -z | xargs -0 tar -cf -) | tar -xf - -C rootfs/src
cp "$ROOT/tests/other-distro-inner.sh" rootfs/other-distro-inner.sh

root() {
    "$PROOT" -0 -r rootfs -b /dev -b /proc -b /sys -w / \
        /usr/bin/env -i PATH=/usr/sbin:/usr/bin:/sbin:/bin HOME=/root TERM=dumb LANG=C.UTF-8 \
        /bin/bash /other-distro-inner.sh "$1"
}
alice() {
    "$PROOT" -i 1000:1000 -r rootfs -b /dev -b /proc -b /sys -w /home/alice \
        /usr/bin/env -i PATH=/home/alice/.nix-profile/bin:/usr/bin:/bin HOME=/home/alice \
        USER=alice TERM=dumb LANG=C.UTF-8 /bin/bash /other-distro-inner.sh "$1"
}
root setup
alice install
root session
alice x
root uninstall
