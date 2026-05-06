# xmonad as a river 0.4 window manager

River 0.4 is a non-monolithic compositor: the compositor owns Wayland and
rendering plumbing, while an external client implementing
`river-window-management-v1` owns window-management policy.  That is the right
boundary for an xmonad port.

The previous `river-layout-v3` spike only answered layout demands from
`river-classic`.  It could reuse `LayoutClass`, but river still owned tags,
focus, input, and visibility.  The non-monolithic protocol instead gives us
stable windows, outputs, seats, key-binding protocols, and explicit manage and
render phases.  Those map much more directly to xmonad's core.

## Core model

`XMonad.River.WindowManager` is the new transport-independent core.

- `RiverWMWindowId` is the stable river window object.  The core maps it to a
  synthetic xmonad `Window` and stores it in a real `StackSet`.
- `RiverWMOutputId` plus output position/dimensions becomes xmonad screen
  geometry.  This lets xmonad layouts run per visible workspace/output.
- `RiverWMSeatId` is tracked separately so manage phases can set focus through
  river's seat objects.
- `RiverWMEvent` is the protocol-facing event vocabulary: output changes,
  window lifecycle, dimensions, seats, `manage_start`, and `render_start`.
- `RiverWMRequest` is the frontend-facing command vocabulary: get a window
  node, propose dimensions, set tiled edges, focus, set render position,
  show/hide windows, request another manage cycle, and finish manage/render.
- `modifyRiverWMStackSet` is the first bridge for xmonad-style operations:
  focus, swap, view, shift, and similar pure `StackSet` transformations can be
  applied and then turned into a river `manage_dirty` request.

The module deliberately does not import a Wayland binding.  The eventual
Wayland frontend should be thin: bind `river_window_manager_v1`, translate
events into `RiverWMEvent`, run the Haskell core, and translate
`RiverWMRequest` back to protocol requests.

`XMonad.River.WindowManager.Wayland` is the native frontend.  It is generated
from the Wayland XML protocol descriptions with `hs-wayland-scanner` and binds
`river_window_manager_v1` directly from Haskell.  The frontend keeps Wayland
object pointers local, assigns stable Haskell-side IDs, and translates callback
events into the transport-neutral core.

`XMonad.River.WindowManager.TextProtocol` remains as a deterministic test and
preview harness.  A frontend can write events such as:

```text
output-created 7
output-dimensions 7 1280 720
seat-created 1
window-created 1
manage-start
render-start
```

The Haskell engine replies with request batches terminated by `done`:

```text
get-window-node 1
done
propose-dimensions 1 1280 720
focus-window 1 1
manage-finish
done
```

`tools/xmonad-river-wm-engine` is a small executable using
`Tall ||| Mirror Tall ||| Full` over this text protocol.  The native equivalent
is `tools/xmonad-river-wm-native`.

## Manage and render mapping

River's window-management protocol is globally double-buffered:

1. River sends state changes and `manage_start`.
2. The WM proposes window-management state and ends with `manage_finish`.
3. River configures clients and sends window dimensions.
4. River sends `render_start`.
5. The WM applies rendering state and ends with `render_finish`.

The xmonad mapping is:

- On `manage_start`, run `runLayout` for each visible screen/workspace.
- For each rectangle returned by the layout, emit
  `RiverWMProposeDimensions` and `RiverWMSetTiled`.
- Store the desired rectangle per stable window.
- For the focused xmonad window, emit `RiverWMFocusWindow` for each seat.
- On `render_start`, emit `RiverWMSetPosition` and `RiverWMShowWindow` for
  windows that have both a desired rectangle and a river dimensions event.
- Emit `RiverWMHideWindow` for windows omitted by the layout or hidden on other
  workspaces.

This is the important semantic win over `river-layout-v3`: xmonad layouts such
as `Full` can remain honest.  If `Full` returns one focused window, the river WM
core hides the other windows instead of backfilling fake overlapping rectangles.

## xmonad-contrib adaptation

The preservation target is still the layout authoring interface.  Pure layouts
and layouts that respond to normal `Message`s should work with little or no
change because the core calls `runLayout`, `handleMessage`, and `description`.

Modules that assume X11-side window properties, X event hooks, or direct
mapping/unmapping need river-native replacements.  The likely split is:

- Keep `LayoutClass` and most layout combinators intact.
- Rebuild manage hooks around river app-id/title/parent/decoration events.
- Rebuild key and mouse bindings on top of `river-xkb-bindings-v1`,
  `river-input-management-v1`, and `river_seat_v1` operations.
- Treat `Operations.windows` and focus/shift helpers as reusable logic once the
  event loop can turn their `WindowSet` changes into `RiverWMRequest`s.

## Testing ladder

The current tests are pure Haskell properties.  They exercise the protocol
boundary without a compositor:

```sh
nix develop --no-write-lock-file -c cabal test all --test-options='--quickcheck-tests=20'
```

The sample engine can also be driven directly:

```sh
printf '%s\n' \
  'output-created 7' \
  'output-dimensions 7 100 60' \
  'seat-created 1' \
  'window-created 1' \
  'window-created 2' \
  'manage-start' \
  'window-dimensions 1 50 60' \
  'window-dimensions 2 50 60' \
  'render-start' |
  nix develop --no-write-lock-file -c cabal run -v0 xmonad-river-wm-engine
```

Layout previews can be regenerated with:

```sh
scripts/render-river-wm-layout-previews.sh
```

This writes individual SVG/PNG previews and a contact sheet under
`docs/screenshots/`.

The native Wayland binding layer can be smoke-tested against river's headless
wlroots backend:

```sh
nix develop --no-write-lock-file -c cabal build xmonad-river-wm-native
nix develop --no-write-lock-file -c nix shell nixpkgs#river --command \
  scripts/smoke-river-wayland-headless.sh
```

That smoke test starts river 0.4 headlessly, launches the native Haskell
window manager as river's init command, and asserts that it binds
`river_window_manager_v1`.

Those properties verify that:

- stable river windows are inserted into xmonad's `StackSet`;
- `Tall` produces river manage requests for stable windows;
- `Shrink` updates the layout and asks river for another manage sequence;
- pure `StackSet` operations, such as focus changes, ask river for another
  manage sequence;
- `Full` hides windows that xmonad intentionally omits from the layout.
- the text protocol parses frontend events and formats request batches for a
  future Wayland shim.

The next integration test should not need a full VM.  River and wlroots support
a headless backend, so a smoke test can run under `WLR_BACKENDS=headless`:

1. Start river 0.4 with `river -c <init-script>`.
2. The init script starts the xmonad river WM frontend.
3. Start a couple of Wayland demo clients against river's socket.
4. Drive a layout command through a temporary control path or through
   `river-xkb-bindings-v1`.
5. Assert from the frontend trace that river sent `manage_start` and
   `render_start`, xmonad proposed dimensions, and the render phase placed and
   showed the expected windows.

A VM is still useful for manual interactive validation, especially keyboard
bindings, pointer operations, and multi-output behavior.  It should not be the
fast path for regression tests.

## Native frontend shape

The native frontend is intentionally just a protocol adapter:

- generated modules live under `generated/river-wayland`;
- vendored XML inputs live under `protocols/`;
- `scripts/generate-river-wayland-bindings.sh` reruns `hws`;
- `XMonad.River.WindowManager.Wayland` owns listener lifetimes and object maps;
- `XMonad.River.WindowManager` stays independent of Wayland and remains the
  place where layout semantics are tested.

The next frontend work is to move from "binds and can answer manage/render
callbacks" to "fully useful session": xkb bindings for layout/focus commands,
window metadata events for manage hooks, and richer handling of pointer
operations.
