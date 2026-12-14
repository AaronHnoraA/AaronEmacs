#!/bin/sh
# SPDX-License-Identifier: GPL-3.0-or-later
set -eu
source_dir=$(CDPATH= cd -- "$(dirname -- "$0")" && pwd)
build_dir=$(CDPATH= cd -- "$source_dir/../.." && pwd)/var/portal-ghostty

for directory in /opt/homebrew/bin /usr/local/bin /opt/local/bin; do
    case ":$PATH:" in *":$directory:"*) ;; *) PATH=$PATH:$directory ;; esac
done
export PATH

if [ -n "${EMACS:-}" ]; then set -- "-DEMACS=$EMACS" "$@"; fi
if [ -n "${EMACS_INCLUDE:-}" ]; then set -- "-DEMACS_INCLUDE=$EMACS_INCLUDE" "$@"; fi
mkdir -p "$build_dir"
lockf -k -t 0 "$build_dir/.build.lock" /bin/sh -ec '
    source_dir=$1 build_dir=$2
    shift 2
    cmake -G Ninja -S "$source_dir" -B "$build_dir" "$@"
    cmake --build "$build_dir"
' portal-ghostty "$source_dir" "$build_dir" "$@"

# Keep the configured appearance on fresh installations without replacing a
# user's Ghostty configuration.
ghostty_config="${XDG_CONFIG_HOME:-$HOME/.config}/ghostty/config"
if [ ! -e "$ghostty_config" ] && [ ! -L "$ghostty_config" ]; then
    mkdir -p "$(dirname -- "$ghostty_config")"
    ln -s "$source_dir/../../lisp/core/aaron-ui/ghostty.conf" "$ghostty_config"
fi
