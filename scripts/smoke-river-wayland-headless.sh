#!/usr/bin/env bash
set -euo pipefail

repo_root="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd)"
timeout_duration="${XMONAD_RIVER_SMOKE_TIMEOUT:-6s}"
display_name="${XMONAD_RIVER_SMOKE_DISPLAY:-xmonad-river-smoke-$$}"
log_dir="${XMONAD_RIVER_SMOKE_LOG_DIR:-${TMPDIR:-/tmp}/xmonad-river-smoke-$$}"
native_bin="${XMONAD_RIVER_NATIVE_BIN:-}"

if ! command -v river >/dev/null; then
  echo "river is not on PATH; try: nix shell nixpkgs#river --command $0" >&2
  exit 127
fi

if [ -z "$native_bin" ]; then
  native_bin="$(cd "$repo_root" && cabal list-bin xmonad-river-wm-native)"
fi

mkdir -p "$log_dir"

native_log="$log_dir/xmonad-river-wm-native.log"
river_log="$log_dir/river.log"
init_command="exec \"$native_bin\" >\"$native_log\" 2>&1"

set +e
WAYLAND_DISPLAY="$display_name" \
WLR_BACKENDS=headless \
WLR_LIBINPUT_NO_DEVICES=1 \
timeout "$timeout_duration" \
  river -no-xwayland -log-level info -c "$init_command" \
  >"$river_log" 2>&1
status=$?
set -e

if [ "$status" -ne 0 ] && [ "$status" -ne 124 ]; then
  echo "river exited with status $status" >&2
  echo "river log: $river_log" >&2
  echo "native log: $native_log" >&2
  exit "$status"
fi

if ! grep -q "bound river_window_manager_v1" "$native_log"; then
  echo "native river WM did not bind river_window_manager_v1" >&2
  echo "river log: $river_log" >&2
  echo "native log: $native_log" >&2
  exit 1
fi

if ! grep -q "bound river_layer_shell_v1" "$native_log"; then
  echo "native river WM did not bind river_layer_shell_v1" >&2
  echo "river log: $river_log" >&2
  echo "native log: $native_log" >&2
  exit 1
fi

echo "native river WM bound river_window_manager_v1 and river_layer_shell_v1"
echo "river log: $river_log"
echo "native log: $native_log"
