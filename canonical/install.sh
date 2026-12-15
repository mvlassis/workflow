#!/usr/bin/env bash
# Install the rerun-ci systemd user units (symlinked from this directory) and enable the timer.
set -euo pipefail

DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
UNIT_DIR="$HOME/.config/systemd/user"

chmod +x "$DIR/rerun-failed-ci.sh"
mkdir -p "$UNIT_DIR"
ln -sf "$DIR/rerun-ci.service" "$UNIT_DIR/rerun-ci.service"
ln -sf "$DIR/rerun-ci.timer" "$UNIT_DIR/rerun-ci.timer"

systemctl --user daemon-reload
systemctl --user enable --now rerun-ci.timer
loginctl enable-linger "$USER"

systemctl --user list-timers rerun-ci.timer
