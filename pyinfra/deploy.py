"""Install the packages these dotfiles strictly need.

Run from the repo root (./install does this):

    pyinfra -y @local pyinfra/deploy.py

Environment knobs:
    DOTS_DESKTOP=1  also install the X11 bits used by X/ (Linux only).
    DOTS_EXTRAS=1   also install optional language toolchains.
    DOTS_GUIX=0     never use guix, even if it is on PATH.

Package choice:
    core    git, curl, sbcl (stow.lisp, .sbclrc, scripts), emacs, plus a C
            compiler and make (treesit grammars, package-vc :make builds).
    desktop only what X/.config/x11/xprofile and xinitrc call.
Everything else in the dotfiles is guarded by `command -v`/`executable-find`
and is deliberately left out.
"""

import os

from pyinfra import host, logger
from pyinfra.facts.server import LinuxDistribution, Os, Which
from pyinfra.operations import apt, brew, pacman, server

DESKTOP = os.environ.get("DOTS_DESKTOP") == "1"
EXTRAS = os.environ.get("DOTS_EXTRAS") == "1"
USE_GUIX = os.environ.get("DOTS_GUIX", "1") == "1"

# Logical package -> name per package manager. None = skip on that manager.
CORE = {
    #          brew     pacman    apt      guix
    "git":   (None,    "git",    "git",   "git"),            # macOS: Xcode CLT
    "curl":  (None,    "curl",   "curl",  "curl"),           # macOS ships curl
    "sbcl":  ("sbcl",  "sbcl",   "sbcl",  "sbcl"),
    "cc":    (None,    "gcc",    "gcc",   "gcc-toolchain"),  # macOS: Xcode CLT
    "make":  (None,    "make",   "make",  "make"),
    # emacs on macOS comes from the emacs-plus cask below.
    "emacs": (None,    "emacs",  "emacs", "emacs"),
}

DESKTOP_PKGS = {
    "xinit":     (None, "xorg-xinit",     "xinit",            "xinit"),
    "xrdb":      (None, "xorg-xrdb",      "x11-xserver-utils", "xrdb"),
    "xset":      (None, "xorg-xset",      "x11-xserver-utils", "xset"),
    "setxkbmap": (None, "xorg-setxkbmap", "x11-xkb-utils",    "setxkbmap"),
    "sxhkd":     (None, "sxhkd",          "sxhkd",            "sxhkd"),
    "picom":     (None, "picom",          "picom",            "picom"),
    "xclip":     (None, "xclip",          "xclip",            "xclip"),
    # hsetroot is AUR-only on Arch; xprofile skips it when absent.
    "hsetroot":  (None, None,             "hsetroot",         "hsetroot"),
}

EXTRA_PKGS = {
    "chez":   ("chezscheme", "chez-scheme", "chezscheme", "chez-scheme"),
    "racket": (None,         "racket",      "racket",     "racket"),
    "mu":     ("mu",         None,          "maildir-utils", "mu"),
}

COL = {"brew": 0, "pacman": 1, "apt": 2, "guix": 3}


def pick(manager, *tables):
    names = []
    for table in tables:
        for row in table.values():
            name = row[COL[manager]]
            if name and name not in names:
                names.append(name)
    return names


def is_guix_system():
    distro = host.get_fact(LinuxDistribution) or {}
    return (distro.get("release_meta") or {}).get("ID") == "guix"


tables = [CORE]
if EXTRAS:
    tables.append(EXTRA_PKGS)

os_name = host.get_fact(Os)

if os_name == "Darwin":
    if not host.get_fact(Which, command="brew"):
        raise SystemExit("Homebrew not found: install it first (https://brew.sh).")
    brew.packages(name="brew: core", packages=pick("brew", *tables))
    casks = ["d12frosted/emacs-plus/emacs-plus-app@next"]
    if EXTRAS:
        casks.append("racket")
    # Shell, not brew.casks: that fact lists *every* installed cask and
    # aborts if any of them lives in a tap brew considers untrusted.
    server.shell(
        name="brew: casks",
        commands=[
            "brew tap d12frosted/emacs-plus",
            "brew trust d12frosted/emacs-plus 2>/dev/null || true",
        ]
        + [f"brew list --cask {c} >/dev/null 2>&1 || brew install --cask {c}"
           for c in casks],
    )
    if DESKTOP:
        logger.warning("DOTS_DESKTOP ignored on macOS (X/ is Linux-only).")

elif os_name == "Linux":
    if DESKTOP:
        tables.append(DESKTOP_PKGS)
    have_guix = USE_GUIX and host.get_fact(Which, command="guix")

    if have_guix and is_guix_system():
        # Guix System: home-config.scm is the source of truth for user pkgs.
        server.shell(
            name="guix home reconfigure",
            commands=["guix home reconfigure ~/.config/guix/home-config.scm"],
        )
    elif have_guix:
        # Foreign distro with guix: keep user packages out of the system PM.
        server.shell(
            name="guix install",
            commands=["guix install " + " ".join(pick("guix", *tables))],
        )
    elif host.get_fact(Which, command="pacman"):
        pacman.packages(
            name="pacman", packages=pick("pacman", *tables), update=True, _sudo=True
        )
    elif host.get_fact(Which, command="apt-get"):
        apt.packages(
            name="apt", packages=pick("apt", *tables), update=True, _sudo=True
        )
    else:
        raise SystemExit("No supported package manager (guix, pacman, apt).")

else:
    raise SystemExit(f"Unsupported OS: {os_name}")
