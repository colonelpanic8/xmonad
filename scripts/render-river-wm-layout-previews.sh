#!/usr/bin/env bash
set -euo pipefail

ROOT="$(git rev-parse --show-toplevel)"
OUT_DIR="$ROOT/docs/screenshots"
mkdir -p "$OUT_DIR"

nix develop --no-write-lock-file -c cabal build xmonad-river-wm-engine >/dev/null
ENGINE="$(nix develop --no-write-lock-file -c cabal list-bin xmonad-river-wm-engine | tail -n1)"

SCREEN_W=1280
SCREEN_H=720
WINDOWS=(1 2 3 4)
COLORS=("#38bdf8" "#f97316" "#22c55e" "#a78bfa")

declare -a REQUESTS=()
declare -a ORDER=()
declare -A WIN_W=()
declare -A WIN_H=()
declare -A WIN_X=()
declare -A WIN_Y=()
declare -A WIN_VISIBLE=()

read_batch() {
  REQUESTS=()
  local line
  while true; do
    if ! IFS= read -r line <&"$ENGINE_OUT"; then
      echo "xmonad-river-wm-engine exited before completing a response batch" >&2
      exit 1
    fi
    [[ "$line" == "done" ]] && break
    REQUESTS+=("$line")
  done
}

send_line() {
  printf '%s\n' "$1" >&"$ENGINE_IN"
  read_batch
}

parse_manage_requests() {
  local line op win width height rest
  for line in "${REQUESTS[@]}"; do
    read -r op win width height rest <<<"$line"
    if [[ "$op" == "propose-dimensions" ]]; then
      WIN_W[$win]="$width"
      WIN_H[$win]="$height"
    fi
  done
}

parse_render_requests() {
  local win
  ORDER=()
  for win in "${WINDOWS[@]}"; do
    WIN_VISIBLE[$win]=0
  done

  local line op a b c
  for line in "${REQUESTS[@]}"; do
    read -r op a b c <<<"$line"
    case "$op" in
      set-position)
        WIN_X[$a]="$b"
        WIN_Y[$a]="$c"
        ;;
      show-window)
        WIN_VISIBLE[$a]=1
        ;;
      hide-window)
        WIN_VISIBLE[$a]=0
        ;;
      place-window-top)
        ORDER+=("$a")
        ;;
    esac
  done
}

draw_window() {
  local svg="$1" win="$2"
  local x="${WIN_X[$win]:-0}"
  local y="${WIN_Y[$win]:-0}"
  local w="${WIN_W[$win]:-0}"
  local h="${WIN_H[$win]:-0}"
  local index=$((win - 1))
  local color="${COLORS[$index]}"
  local sx=$((80 + x))
  local sy=$((130 + y))
  local label_x=$((sx + w / 2))
  local label_y=$((sy + h / 2))

  {
    printf '  <g>\n'
    printf '    <rect x="%s" y="%s" width="%s" height="%s" rx="7" fill="%s" stroke="#f8fafc" stroke-width="3"/>\n' "$sx" "$sy" "$w" "$h" "$color"
    printf '    <rect x="%s" y="%s" width="%s" height="30" rx="7" fill="#0f172a" opacity="0.86"/>\n' "$sx" "$sy" "$w"
    printf '    <circle cx="%s" cy="%s" r="5" fill="#ef4444"/>\n' "$((sx + 16))" "$((sy + 15))"
    printf '    <circle cx="%s" cy="%s" r="5" fill="#f59e0b"/>\n' "$((sx + 34))" "$((sy + 15))"
    printf '    <circle cx="%s" cy="%s" r="5" fill="#10b981"/>\n' "$((sx + 52))" "$((sy + 15))"
    printf '    <text x="%s" y="%s" text-anchor="middle" dominant-baseline="middle" font-family="monospace" font-size="42" font-weight="700" fill="#082f49">window %s</text>\n' "$label_x" "$label_y" "$win"
    printf '    <text x="%s" y="%s" text-anchor="middle" font-family="monospace" font-size="18" fill="#e2e8f0">%sx%s @ %s,%s</text>\n' "$label_x" "$((label_y + 38))" "$w" "$h" "$x" "$y"
    printf '  </g>\n'
  } >>"$svg"
}

render_svg() {
  local title="$1"
  local subtitle="$2"
  local stem="$3"
  local svg="$OUT_DIR/$stem.svg"
  local png="$OUT_DIR/$stem.png"

  {
    printf '<svg xmlns="http://www.w3.org/2000/svg" width="1440" height="920" viewBox="0 0 1440 920">\n'
    printf '  <defs>\n'
    printf '    <linearGradient id="screen" x1="0" x2="1"><stop offset="0" stop-color="#111827"/><stop offset="1" stop-color="#172554"/></linearGradient>\n'
    printf '  </defs>\n'
    printf '  <rect width="1440" height="920" fill="#e5e7eb"/>\n'
    printf '  <text x="80" y="58" font-family="Inter, system-ui, sans-serif" font-size="34" font-weight="800" fill="#111827">%s</text>\n' "$title"
    printf '  <text x="80" y="92" font-family="Inter, system-ui, sans-serif" font-size="18" fill="#475569">%s</text>\n' "$subtitle"
    printf '  <rect x="62" y="112" width="1316" height="756" rx="22" fill="#020617"/>\n'
    printf '  <rect x="80" y="130" width="%s" height="%s" rx="10" fill="url(#screen)" stroke="#334155" stroke-width="2"/>\n' "$SCREEN_W" "$SCREEN_H"
    printf '  <text x="704" y="884" text-anchor="middle" font-family="monospace" font-size="16" fill="#475569">rendered from xmonad-river-wm-engine set-position/show-window requests</text>\n'
  } >"$svg"

  local placed=()
  local win
  for win in "${ORDER[@]}"; do
    if [[ "${WIN_VISIBLE[$win]:-0}" == "1" ]]; then
      draw_window "$svg" "$win"
      placed+=("$win")
    fi
  done
  for win in "${WINDOWS[@]}"; do
    if [[ "${WIN_VISIBLE[$win]:-0}" == "1" && ! " ${placed[*]} " =~ " $win " ]]; then
      draw_window "$svg" "$win"
    fi
  done

  local hidden=()
  for win in "${WINDOWS[@]}"; do
    if [[ "${WIN_VISIBLE[$win]:-0}" != "1" ]]; then
      hidden+=("#$win")
    fi
  done
  if (( ${#hidden[@]} > 0 )); then
    printf '  <text x="104" y="834" font-family="monospace" font-size="18" fill="#cbd5e1">hidden by layout: %s</text>\n' "${hidden[*]}" >>"$svg"
  fi
  printf '</svg>\n' >>"$svg"

  inkscape "$svg" --export-type=png --export-filename="$png" >/dev/null 2>&1
  printf '%s\n' "$png"
}

manage_and_render() {
  local title="$1"
  local subtitle="$2"
  local stem="$3"
  local win

  send_line "manage-start"
  parse_manage_requests

  for win in "${WINDOWS[@]}"; do
    if [[ -n "${WIN_W[$win]:-}" && -n "${WIN_H[$win]:-}" ]]; then
      send_line "window-dimensions $win ${WIN_W[$win]} ${WIN_H[$win]}"
    fi
  done

  send_line "render-start"
  parse_render_requests
  render_svg "$title" "$subtitle" "$stem"
}

render_contact_sheet() {
  local svg="$OUT_DIR/xmonad-river-layouts.svg"
  local png="$OUT_DIR/xmonad-river-layouts.png"
  {
    printf '<svg xmlns="http://www.w3.org/2000/svg" width="1600" height="1040" viewBox="0 0 1600 1040">\n'
    printf '  <rect width="1600" height="1040" fill="#e5e7eb"/>\n'
    printf '  <text x="60" y="70" font-family="Inter, system-ui, sans-serif" font-size="38" font-weight="800" fill="#111827">xmonad-controlled river layouts</text>\n'
    printf '  <text x="60" y="105" font-family="Inter, system-ui, sans-serif" font-size="18" fill="#475569">Generated by driving the river 0.4 WM text protocol through xmonad LayoutClass state.</text>\n'
    printf '  <image href="01-tall.png" x="50" y="140" width="710" height="454"/>\n'
    printf '  <image href="02-tall-shrink.png" x="840" y="140" width="710" height="454"/>\n'
    printf '  <image href="03-mirror-tall.png" x="50" y="570" width="710" height="454"/>\n'
    printf '  <image href="04-full.png" x="840" y="570" width="710" height="454"/>\n'
    printf '</svg>\n'
  } >"$svg"
  inkscape "$svg" --export-type=png --export-filename="$png" >/dev/null 2>&1
  printf '%s\n' "$png"
}

coproc ENGINE_PROC { "$ENGINE"; }
ENGINE_PID="$ENGINE_PROC_PID"
exec {ENGINE_IN}>&"${ENGINE_PROC[1]}"
exec {ENGINE_OUT}<&"${ENGINE_PROC[0]}"

cleanup_engine() {
  exec {ENGINE_IN}>&- 2>/dev/null || true
  exec {ENGINE_OUT}<&- 2>/dev/null || true
  kill "$ENGINE_PID" 2>/dev/null || true
  wait "$ENGINE_PID" 2>/dev/null || true
}
trap cleanup_engine EXIT

send_line "output-created 1"
send_line "output-dimensions 1 $SCREEN_W $SCREEN_H"
send_line "seat-created 1"
for win in "${WINDOWS[@]}"; do
  send_line "window-created $win"
done

manage_and_render \
  "Tall" \
  "Initial xmonad Tall layout: one master pane and three stack panes." \
  "01-tall"

send_line "command shrink"
manage_and_render \
  "Tall after Shrink" \
  "The same river windows after xmonad handled a Shrink layout message." \
  "02-tall-shrink"

send_line "command next-layout"
manage_and_render \
  "Mirror Tall" \
  "xmonad NextLayout switched to Mirror Tall while river kept the same windows." \
  "03-mirror-tall"

send_line "command next-layout"
manage_and_render \
  "Full" \
  "xmonad Full returns only the focused window; the river WM core hides the rest." \
  "04-full"

render_contact_sheet

cleanup_engine
trap - EXIT
