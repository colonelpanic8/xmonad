#!/usr/bin/env bash
set -euo pipefail

repo_root="$(cd -- "$(dirname -- "${BASH_SOURCE[0]}")/.." && pwd)"

hws \
  -p "$repo_root/generated/river-wayland" \
  -n XMonad.River.Generated \
  -r Client \
  "$repo_root/protocols/wayland.xml" \
  "$repo_root/protocols/river-window-management-v1.xml" \
  "$repo_root/protocols/river-xkb-bindings-v1.xml" \
  "$repo_root/protocols/river-layer-shell-v1.xml"

xkb_client="$repo_root/generated/river-wayland/src/XMonad/River/Generated/Wayland/Client/Protocol/RiverXkbBindingsV1.hsc"
layer_client="$repo_root/generated/river-wayland/src/XMonad/River/Generated/Wayland/Client/Protocol/RiverLayerShellV1.hsc"
wm_protocol_import="import XMonad.River.Generated.Wayland.Protocol.RiverWindowManagementV1"
xkb_protocol_import="import XMonad.River.Generated.Wayland.Protocol.RiverXkbBindingsV1"
layer_protocol_import="import XMonad.River.Generated.Wayland.Protocol.RiverLayerShellV1"
wm_client_import="import XMonad.River.Generated.Wayland.Client.Protocol.RiverWindowManagementV1"

if ! grep -q "$wm_protocol_import" "$xkb_client"; then
  tmp_file="$(mktemp)"
  awk \
    -v after="$xkb_protocol_import" \
    -v insert="$wm_protocol_import" \
    '{ print; if ($0 == after) print insert }' \
    "$xkb_client" > "$tmp_file"
  mv "$tmp_file" "$xkb_client"
fi

if ! grep -q "$wm_protocol_import" "$layer_client"; then
  tmp_file="$(mktemp)"
  awk \
    -v after="$layer_protocol_import" \
    -v insert="$wm_protocol_import" \
    '{ print; if ($0 == after) print insert }' \
    "$layer_client" > "$tmp_file"
  mv "$tmp_file" "$layer_client"
fi

if ! grep -q "$wm_client_import" "$layer_client"; then
  tmp_file="$(mktemp)"
  awk \
    -v after="import Foreign.C.Types" \
    -v insert="$wm_client_import" \
    '{ print; if ($0 == after) print insert }' \
    "$layer_client" > "$tmp_file"
  mv "$tmp_file" "$layer_client"
fi
