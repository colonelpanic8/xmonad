{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-----------------------------------------------------------------------------
-- |
-- Module      :  XMonad.River.WindowManager.Wayland
-- Copyright   :  (c) The xmonad contributors
-- License     :  BSD3-style (see LICENSE)
--
-- Maintainer  :  xmonad@haskell.org
-- Stability   :  experimental
-- Portability :  not portable
--
-- Native @river-window-management-v1@ frontend for the transport-neutral river
-- window-manager core.
--
-- This module is deliberately thin.  It owns Wayland object lifetimes and
-- translates protocol callbacks into 'RiverWMEvent' values, while all layout
-- and StackSet policy remains in "XMonad.River.WindowManager".
-----------------------------------------------------------------------------

module XMonad.River.WindowManager.Wayland
  ( RiverWMWaylandAction
  , RiverWMWaylandConfig(..)
  , RiverWMWaylandKeyBinding(..)
  , RiverWMWaylandModifiers
  , riverWMWaylandModifierNone
  , riverWMWaylandModifierShift
  , riverWMWaylandModifierCtrl
  , riverWMWaylandModifierAlt
  , riverWMWaylandModifierHyper
  , riverWMWaylandModifierSuper
  , riverWMWaylandModifierMod5
  , runRiverWMWayland
  , runRiverWMWaylandConfig
  , runRiverWMWaylandOnDisplay
  , runRiverWMWaylandConfigOnDisplay
  ) where

import Control.Monad (unless, void, when)
import Data.Int (Int32)
import Data.IORef
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import Data.Word (Word32)
import Foreign hiding (void)
import Foreign.C.String
import Foreign.C.Types
import Graphics.X11.Xlib (Dimension, Position, Window)
import System.Exit (exitFailure, exitSuccess)
import System.IO (hFlush, stdout)

import XMonad.Core (LayoutClass)
import XMonad.River.Generated.Wayland.Client.Core
import XMonad.River.Generated.Wayland.Client.Protocol.RiverLayerShellV1
import XMonad.River.Generated.Wayland.Client.Protocol.RiverWindowManagementV1
import XMonad.River.Generated.Wayland.Client.Protocol.RiverXkbBindingsV1
import XMonad.River.Generated.Wayland.Client.Protocol.Wayland
import XMonad.River.Generated.Wayland.Protocol.RiverLayerShellV1
import XMonad.River.Generated.Wayland.Protocol.RiverWindowManagementV1
import XMonad.River.Generated.Wayland.Protocol.Wayland
import XMonad.River.WindowManager

type RiverWMWaylandAction l =
  RiverWMState l -> IO ([RiverWMRequest], RiverWMState l)

type RiverWMWaylandModifiers = RIVER_SEAT_V1_MODIFIERS

riverWMWaylandModifierNone, riverWMWaylandModifierShift, riverWMWaylandModifierCtrl, riverWMWaylandModifierAlt,
  riverWMWaylandModifierHyper, riverWMWaylandModifierSuper, riverWMWaylandModifierMod5
  :: RiverWMWaylandModifiers
riverWMWaylandModifierNone = RIVER_SEAT_V1_MODIFIERS_NONE
riverWMWaylandModifierShift = RIVER_SEAT_V1_MODIFIERS_SHIFT
riverWMWaylandModifierCtrl = RIVER_SEAT_V1_MODIFIERS_CTRL
riverWMWaylandModifierAlt = RIVER_SEAT_V1_MODIFIERS_MOD1
riverWMWaylandModifierHyper = RIVER_SEAT_V1_MODIFIERS_MOD3
riverWMWaylandModifierSuper = RIVER_SEAT_V1_MODIFIERS_MOD4
riverWMWaylandModifierMod5 = RIVER_SEAT_V1_MODIFIERS_MOD5

data RiverWMWaylandKeyBinding l = RiverWMWaylandKeyBinding
  { riverWMWaylandKeyModifiers :: !RIVER_SEAT_V1_MODIFIERS
  , riverWMWaylandKeyKeysym :: !Word32
  , riverWMWaylandKeyAction :: !(RiverWMWaylandAction l)
  }

data RiverWMWaylandConfig l = RiverWMWaylandConfig
  { riverWMWaylandInitialState :: !(RiverWMState l)
  , riverWMWaylandKeyBindings :: ![RiverWMWaylandKeyBinding l]
  }

data RiverWaylandRuntime l = RiverWaylandRuntime
  { riverWaylandCoreState :: !(RiverWMState l)
  , riverWaylandDisplay :: !(Ptr WlDisplay)
  , riverWaylandManager :: !(Maybe (Ptr RiverWindowManagerV1))
  , riverWaylandXkbBindings :: !(Maybe (Ptr RiverXkbBindingsV1))
  , riverWaylandLayerShell :: !(Maybe (Ptr RiverLayerShellV1))
  , riverWaylandWindows :: !(M.Map RiverWMWindowId (Ptr RiverWindowV1))
  , riverWaylandWindowIds :: !(M.Map (Ptr RiverWindowV1) RiverWMWindowId)
  , riverWaylandNodes :: !(M.Map RiverWMWindowId (Ptr RiverNodeV1))
  , riverWaylandOutputs :: !(M.Map RiverWMOutputId (Ptr RiverOutputV1))
  , riverWaylandOutputIds :: !(M.Map (Ptr RiverOutputV1) RiverWMOutputId)
  , riverWaylandLayerOutputs :: !(M.Map (Ptr RiverOutputV1) (Ptr RiverLayerShellOutputV1))
  , riverWaylandLayerOutputIds :: !(M.Map (Ptr RiverLayerShellOutputV1) RiverWMOutputId)
  , riverWaylandSeats :: !(M.Map RiverWMSeatId (Ptr RiverSeatV1))
  , riverWaylandSeatIds :: !(M.Map (Ptr RiverSeatV1) RiverWMSeatId)
  , riverWaylandLayerSeats :: !(M.Map (Ptr RiverSeatV1) (Ptr RiverLayerShellSeatV1))
  , riverWaylandLayerSeatIds :: !(M.Map (Ptr RiverLayerShellSeatV1) RiverWMSeatId)
  , riverWaylandConfiguredKeyBindings :: ![RiverWMWaylandKeyBinding l]
  , riverWaylandXkbBindingActions :: !(M.Map (Ptr RiverXkbBindingV1) (Word32, RIVER_SEAT_V1_MODIFIERS, RiverWMWaylandAction l))
  , riverWaylandEnabledXkbBindings :: !(S.Set (Ptr RiverXkbBindingV1))
  , riverWaylandPendingActions :: ![(Word32, RIVER_SEAT_V1_MODIFIERS, RiverWMWaylandAction l)]
  , riverWaylandNextWindowId :: !Word32
  , riverWaylandNextOutputId :: !Word32
  , riverWaylandNextSeatId :: !Word32
  , riverWaylandListenerPtrs :: ![Ptr ()]
  , riverWaylandCallbackPtrs :: ![FunPtr ()]
  , riverWaylandShouldExit :: !Bool
  }

-- | Connect to the compositor from @$WAYLAND_DISPLAY@ and run xmonad's river
-- window-management core as the active river window manager.
runRiverWMWayland
  :: forall l. (LayoutClass l Window, Read (l Window))
  => RiverWMState l
  -> IO ()
runRiverWMWayland initialState =
  runRiverWMWaylandConfig $
    RiverWMWaylandConfig
      { riverWMWaylandInitialState = initialState
      , riverWMWaylandKeyBindings = []
      }

runRiverWMWaylandConfig
  :: forall l. (LayoutClass l Window, Read (l Window))
  => RiverWMWaylandConfig l
  -> IO ()
runRiverWMWaylandConfig =
  runRiverWMWaylandConfigOnDisplay Nothing

-- | Like 'runRiverWMWayland', but connect to an explicit Wayland display name.
-- Passing 'Nothing' has the same behavior as @wl_display_connect(NULL)@.
runRiverWMWaylandOnDisplay
  :: forall l. (LayoutClass l Window, Read (l Window))
  => Maybe String
  -> RiverWMState l
  -> IO ()
runRiverWMWaylandOnDisplay displayName initialState =
  runRiverWMWaylandConfigOnDisplay displayName $
    RiverWMWaylandConfig
      { riverWMWaylandInitialState = initialState
      , riverWMWaylandKeyBindings = []
      }

runRiverWMWaylandConfigOnDisplay
  :: forall l. (LayoutClass l Window, Read (l Window))
  => Maybe String
  -> RiverWMWaylandConfig l
  -> IO ()
runRiverWMWaylandConfigOnDisplay displayName RiverWMWaylandConfig{..} =
  withMaybeCString displayName $ \displayNamePtr -> do
    display <- wl_display_connect displayNamePtr
    when (display == nullPtr) $ do
      logLine "xmonad-river: failed to connect to Wayland"
      exitFailure
    logLine "xmonad-river: connected to Wayland"
    logLine $ "xmonad-river: configured keybindings=" ++ show (length riverWMWaylandKeyBindings)

    runtimeRef <- newIORef RiverWaylandRuntime
      { riverWaylandCoreState = riverWMWaylandInitialState
      , riverWaylandDisplay = display
      , riverWaylandManager = Nothing
      , riverWaylandXkbBindings = Nothing
      , riverWaylandLayerShell = Nothing
      , riverWaylandWindows = M.empty
      , riverWaylandWindowIds = M.empty
      , riverWaylandNodes = M.empty
      , riverWaylandOutputs = M.empty
      , riverWaylandOutputIds = M.empty
      , riverWaylandLayerOutputs = M.empty
      , riverWaylandLayerOutputIds = M.empty
      , riverWaylandSeats = M.empty
      , riverWaylandSeatIds = M.empty
      , riverWaylandLayerSeats = M.empty
      , riverWaylandLayerSeatIds = M.empty
      , riverWaylandConfiguredKeyBindings = riverWMWaylandKeyBindings
      , riverWaylandXkbBindingActions = M.empty
      , riverWaylandEnabledXkbBindings = S.empty
      , riverWaylandPendingActions = []
      , riverWaylandNextWindowId = 1
      , riverWaylandNextOutputId = 1
      , riverWaylandNextSeatId = 1
      , riverWaylandListenerPtrs = []
      , riverWaylandCallbackPtrs = []
      , riverWaylandShouldExit = False
      }
    stableRuntimeRef <- newStablePtr runtimeRef

    registry <- wl_display_get_registry display
    installRegistryListener @l runtimeRef registry stableRuntimeRef

    void $ wl_display_roundtrip display
    runtime <- readIORef runtimeRef
    case riverWaylandManager runtime of
      Nothing -> do
        logLine "xmonad-river: compositor did not advertise river_window_manager_v1"
        wl_display_disconnect display
        exitFailure
      Just _ -> do
        when (riverWaylandXkbBindings runtime == Nothing) $
          logLine "xmonad-river: compositor did not advertise river_xkb_bindings_v1; keybindings unavailable"
        when (riverWaylandLayerShell runtime == Nothing) $
          logLine "xmonad-river: compositor did not advertise river_layer_shell_v1; layer-shell clients may be unavailable"
        eventLoop runtimeRef display

eventLoop :: IORef (RiverWaylandRuntime l) -> Ptr WlDisplay -> IO ()
eventLoop runtimeRef display = do
  shouldExit <- riverWaylandShouldExit <$> readIORef runtimeRef
  if shouldExit
    then do
      wl_display_disconnect display
      exitSuccess
    else do
      dispatched <- wl_display_dispatch display
      when (dispatched < 0) $ do
        logLine "xmonad-river: Wayland dispatch failed"
        wl_display_disconnect display
        exitFailure
      void $ wl_display_flush display
      eventLoop runtimeRef display

installRegistryListener
  :: forall l. (LayoutClass l Window, Read (l Window))
  => IORef (RiverWaylandRuntime l)
  -> Ptr WlRegistry
  -> StablePtr (IORef (RiverWaylandRuntime l))
  -> IO ()
installRegistryListener runtimeRef registry stableRuntimeRef = do
  globalFun <- mkWlRegistryGlobalCb (registryGlobalCb @l)
  globalRemoveFun <- mkWlRegistryGlobalRemoveCb registryGlobalRemoveCb
  rememberCallbacks runtimeRef [castFunPtr globalFun, castFunPtr globalRemoveFun]
  let listener = WlRegistryListener
        { wlRegistryGlobal = globalFun
        , wlRegistryGlobalRemove = globalRemoveFun
        }
  installListener runtimeRef listener $ \listenerPtr ->
    wl_registry_add_listener registry listenerPtr (castStablePtrToPtr stableRuntimeRef)

registryGlobalCb
  :: forall l. (LayoutClass l Window, Read (l Window))
  => WlRegistryGlobalCb
registryGlobalCb dataPtr registry name interface version = do
  iface <- peekCString interface
  when (iface == "river_window_manager_v1") $ do
    runtimeRef <- runtimeRefFromData @l dataPtr
    managerOpaque <- wl_registry_bind registry name river_window_manager_v1_interface (min 4 version)
    let manager = castPtr managerOpaque
    modifyIORef' runtimeRef $ \runtime ->
      runtime { riverWaylandManager = Just manager }
    installWindowManagerListener @l runtimeRef manager dataPtr
    logLine "xmonad-river: bound river_window_manager_v1"
  when (iface == "river_xkb_bindings_v1") $ do
    runtimeRef <- runtimeRefFromData @l dataPtr
    xkbOpaque <- wl_registry_bind registry name river_xkb_bindings_v1_interface (min 3 version)
    let xkb = castPtr xkbOpaque
    modifyIORef' runtimeRef $ \runtime ->
      runtime { riverWaylandXkbBindings = Just xkb }
    installXkbBindingsForAllSeats @l runtimeRef dataPtr
    logLine "xmonad-river: bound river_xkb_bindings_v1"
  when (iface == "river_layer_shell_v1") $ do
    runtimeRef <- runtimeRefFromData @l dataPtr
    layerShellOpaque <- wl_registry_bind registry name river_layer_shell_v1_interface (min 1 version)
    let layerShell = castPtr layerShellOpaque
    modifyIORef' runtimeRef $ \runtime ->
      runtime { riverWaylandLayerShell = Just layerShell }
    installLayerShellForAllOutputs @l runtimeRef dataPtr
    installLayerShellForAllSeats @l runtimeRef dataPtr
    logLine "xmonad-river: bound river_layer_shell_v1"

registryGlobalRemoveCb :: WlRegistryGlobalRemoveCb
registryGlobalRemoveCb _ _ _ =
  pure ()

installWindowManagerListener
  :: forall l. (LayoutClass l Window, Read (l Window))
  => IORef (RiverWaylandRuntime l)
  -> Ptr RiverWindowManagerV1
  -> Ptr ()
  -> IO ()
installWindowManagerListener runtimeRef manager dataPtr = do
  unavailableFun <- mkRiverWindowManagerV1UnavailableCb windowManagerUnavailableCb
  finishedFun <- mkRiverWindowManagerV1FinishedCb windowManagerFinishedCb
  manageStartFun <- mkRiverWindowManagerV1ManageStartCb (windowManagerManageStartCb @l)
  renderStartFun <- mkRiverWindowManagerV1RenderStartCb (windowManagerRenderStartCb @l)
  sessionLockedFun <- mkRiverWindowManagerV1SessionLockedCb noop2
  sessionUnlockedFun <- mkRiverWindowManagerV1SessionUnlockedCb noop2
  windowFun <- mkRiverWindowManagerV1WindowCb (windowManagerWindowCb @l)
  outputFun <- mkRiverWindowManagerV1OutputCb (windowManagerOutputCb @l)
  seatFun <- mkRiverWindowManagerV1SeatCb (windowManagerSeatCb @l)
  rememberCallbacks runtimeRef
    [ castFunPtr unavailableFun
    , castFunPtr finishedFun
    , castFunPtr manageStartFun
    , castFunPtr renderStartFun
    , castFunPtr sessionLockedFun
    , castFunPtr sessionUnlockedFun
    , castFunPtr windowFun
    , castFunPtr outputFun
    , castFunPtr seatFun
    ]
  let listener = RiverWindowManagerV1Listener
        { riverWindowManagerV1Unavailable = unavailableFun
        , riverWindowManagerV1Finished = finishedFun
        , riverWindowManagerV1ManageStart = manageStartFun
        , riverWindowManagerV1RenderStart = renderStartFun
        , riverWindowManagerV1SessionLocked = sessionLockedFun
        , riverWindowManagerV1SessionUnlocked = sessionUnlockedFun
        , riverWindowManagerV1Window = windowFun
        , riverWindowManagerV1Output = outputFun
        , riverWindowManagerV1Seat = seatFun
        }
  installListener runtimeRef listener $ \listenerPtr ->
    river_window_manager_v1_add_listener manager listenerPtr dataPtr

windowManagerUnavailableCb :: RiverWindowManagerV1UnavailableCb
windowManagerUnavailableCb dataPtr _ = do
  logLine "xmonad-river: river window management is unavailable"
  setShouldExit dataPtr

windowManagerFinishedCb :: RiverWindowManagerV1FinishedCb
windowManagerFinishedCb dataPtr _ =
  setShouldExit dataPtr

windowManagerManageStartCb
  :: forall l. (LayoutClass l Window, Read (l Window))
  => RiverWindowManagerV1ManageStartCb
windowManagerManageStartCb dataPtr _ = do
  runtimeRef <- runtimeRefFromData @l dataPtr
  pending <- drainPendingActions runtimeRef
  unless (null pending) $
    logLine $ "xmonad-river: applying pending key actions=" ++ show (length pending)
  applyPendingActions runtimeRef pending
  applyLayerShellDefaultOutput runtimeRef
  submitEvent @l dataPtr RiverWMManageStart

windowManagerRenderStartCb
  :: forall l. (LayoutClass l Window, Read (l Window))
  => RiverWindowManagerV1RenderStartCb
windowManagerRenderStartCb dataPtr _ =
  submitEvent @l dataPtr RiverWMRenderStart

windowManagerWindowCb
  :: forall l. (LayoutClass l Window, Read (l Window))
  => RiverWindowManagerV1WindowCb
windowManagerWindowCb dataPtr _ window = do
  runtimeRef <- runtimeRefFromData @l dataPtr
  windowId <- registerWindow @l runtimeRef dataPtr window
  submitEvent @l dataPtr (RiverWMWindowCreated windowId)

windowManagerOutputCb
  :: forall l. (LayoutClass l Window, Read (l Window))
  => RiverWindowManagerV1OutputCb
windowManagerOutputCb dataPtr _ output = do
  runtimeRef <- runtimeRefFromData @l dataPtr
  outputId <- registerOutput @l runtimeRef dataPtr output
  submitEvent @l dataPtr (RiverWMOutputCreated outputId)

windowManagerSeatCb
  :: forall l. (LayoutClass l Window, Read (l Window))
  => RiverWindowManagerV1SeatCb
windowManagerSeatCb dataPtr _ seat = do
  runtimeRef <- runtimeRefFromData @l dataPtr
  seatId <- registerSeat @l runtimeRef dataPtr seat
  submitEvent @l dataPtr (RiverWMSeatCreated seatId)

registerWindow
  :: forall l. (LayoutClass l Window, Read (l Window))
  => IORef (RiverWaylandRuntime l)
  -> Ptr ()
  -> Ptr RiverWindowV1
  -> IO RiverWMWindowId
registerWindow runtimeRef dataPtr window = do
  runtime <- readIORef runtimeRef
  case M.lookup window (riverWaylandWindowIds runtime) of
    Just windowId ->
      pure windowId
    Nothing -> do
      let windowId = RiverWMWindowId (riverWaylandNextWindowId runtime)
      installWindowListener @l runtimeRef window dataPtr
      modifyIORef' runtimeRef $ \runtime' ->
        runtime'
          { riverWaylandWindows = M.insert windowId window (riverWaylandWindows runtime')
          , riverWaylandWindowIds = M.insert window windowId (riverWaylandWindowIds runtime')
          , riverWaylandNextWindowId = riverWaylandNextWindowId runtime' + 1
          }
      pure windowId

installWindowListener
  :: forall l. (LayoutClass l Window, Read (l Window))
  => IORef (RiverWaylandRuntime l)
  -> Ptr RiverWindowV1
  -> Ptr ()
  -> IO ()
installWindowListener runtimeRef window dataPtr = do
  closedFun <- mkRiverWindowV1ClosedCb (windowClosedCb @l)
  dimensionsHintFun <- mkRiverWindowV1DimensionsHintCb noop6
  dimensionsFun <- mkRiverWindowV1DimensionsCb (windowDimensionsCb @l)
  appIdFun <- mkRiverWindowV1AppIdCb (windowAppIdCb @l)
  titleFun <- mkRiverWindowV1TitleCb (windowTitleCb @l)
  parentFun <- mkRiverWindowV1ParentCb noopParent
  decorationHintFun <- mkRiverWindowV1DecorationHintCb noopWord32
  pointerMoveFun <- mkRiverWindowV1PointerMoveRequestedCb noopWindowSeat
  pointerResizeFun <- mkRiverWindowV1PointerResizeRequestedCb noopWindowSeatWord32
  showWindowMenuFun <- mkRiverWindowV1ShowWindowMenuRequestedCb noopWindowIntInt
  maximizeFun <- mkRiverWindowV1MaximizeRequestedCb noop2
  unmaximizeFun <- mkRiverWindowV1UnmaximizeRequestedCb noop2
  fullscreenFun <- mkRiverWindowV1FullscreenRequestedCb (windowFullscreenRequestedCb @l)
  exitFullscreenFun <- mkRiverWindowV1ExitFullscreenRequestedCb (windowExitFullscreenRequestedCb @l)
  minimizeFun <- mkRiverWindowV1MinimizeRequestedCb (windowMinimizeRequestedCb @l)
  unreliablePidFun <- mkRiverWindowV1UnreliablePidCb noopInt32
  presentationHintFun <- mkRiverWindowV1PresentationHintCb noopWord32
  identifierFun <- mkRiverWindowV1IdentifierCb (windowIdentifierCb @l)
  rememberCallbacks runtimeRef
    [ castFunPtr closedFun
    , castFunPtr dimensionsHintFun
    , castFunPtr dimensionsFun
    , castFunPtr appIdFun
    , castFunPtr titleFun
    , castFunPtr parentFun
    , castFunPtr decorationHintFun
    , castFunPtr pointerMoveFun
    , castFunPtr pointerResizeFun
    , castFunPtr showWindowMenuFun
    , castFunPtr maximizeFun
    , castFunPtr unmaximizeFun
    , castFunPtr fullscreenFun
    , castFunPtr exitFullscreenFun
    , castFunPtr minimizeFun
    , castFunPtr unreliablePidFun
    , castFunPtr presentationHintFun
    , castFunPtr identifierFun
    ]
  let listener = RiverWindowV1Listener
        { riverWindowV1Closed = closedFun
        , riverWindowV1DimensionsHint = dimensionsHintFun
        , riverWindowV1Dimensions = dimensionsFun
        , riverWindowV1AppId = appIdFun
        , riverWindowV1Title = titleFun
        , riverWindowV1Parent = parentFun
        , riverWindowV1DecorationHint = decorationHintFun
        , riverWindowV1PointerMoveRequested = pointerMoveFun
        , riverWindowV1PointerResizeRequested = pointerResizeFun
        , riverWindowV1ShowWindowMenuRequested = showWindowMenuFun
        , riverWindowV1MaximizeRequested = maximizeFun
        , riverWindowV1UnmaximizeRequested = unmaximizeFun
        , riverWindowV1FullscreenRequested = fullscreenFun
        , riverWindowV1ExitFullscreenRequested = exitFullscreenFun
        , riverWindowV1MinimizeRequested = minimizeFun
        , riverWindowV1UnreliablePid = unreliablePidFun
        , riverWindowV1PresentationHint = presentationHintFun
        , riverWindowV1Identifier = identifierFun
        }
  installListener runtimeRef listener $ \listenerPtr ->
    river_window_v1_add_listener window listenerPtr dataPtr

windowClosedCb
  :: forall l. (LayoutClass l Window, Read (l Window))
  => RiverWindowV1ClosedCb
windowClosedCb dataPtr window = do
  runtimeRef <- runtimeRefFromData @l dataPtr
  runtime <- readIORef runtimeRef
  case M.lookup window (riverWaylandWindowIds runtime) of
    Nothing ->
      pure ()
    Just windowId -> do
      submitEvent @l dataPtr (RiverWMWindowClosed windowId)
      cleanupWindow runtimeRef windowId window

windowDimensionsCb
  :: forall l. (LayoutClass l Window, Read (l Window))
  => RiverWindowV1DimensionsCb
windowDimensionsCb dataPtr window width height = do
  runtimeRef <- runtimeRefFromData @l dataPtr
  runtime <- readIORef runtimeRef
  case M.lookup window (riverWaylandWindowIds runtime) of
    Nothing ->
      pure ()
    Just windowId ->
      submitEvent @l dataPtr $
        RiverWMWindowDimensions windowId (fromIntegral width) (fromIntegral height)

windowAppIdCb
  :: forall l. (LayoutClass l Window, Read (l Window))
  => RiverWindowV1AppIdCb
windowAppIdCb dataPtr window appId =
  withWindowId @l dataPtr window $ \windowId ->
    submitEvent @l dataPtr . RiverWMWindowAppId windowId =<< maybePeekCString appId

windowTitleCb
  :: forall l. (LayoutClass l Window, Read (l Window))
  => RiverWindowV1TitleCb
windowTitleCb dataPtr window title =
  withWindowId @l dataPtr window $ \windowId ->
    submitEvent @l dataPtr . RiverWMWindowTitle windowId =<< maybePeekCString title

windowFullscreenRequestedCb
  :: forall l. (LayoutClass l Window, Read (l Window))
  => RiverWindowV1FullscreenRequestedCb
windowFullscreenRequestedCb dataPtr window output =
  withWindowId @l dataPtr window $ \windowId -> do
    runtimeRef <- runtimeRefFromData @l dataPtr
    runtime <- readIORef runtimeRef
    submitEvent @l dataPtr $
      RiverWMWindowFullscreenRequested windowId (M.lookup output $ riverWaylandOutputIds runtime)

windowExitFullscreenRequestedCb
  :: forall l. (LayoutClass l Window, Read (l Window))
  => RiverWindowV1ExitFullscreenRequestedCb
windowExitFullscreenRequestedCb dataPtr window =
  withWindowId @l dataPtr window $ \windowId ->
    submitEvent @l dataPtr (RiverWMWindowExitFullscreenRequested windowId)

windowMinimizeRequestedCb
  :: forall l. (LayoutClass l Window, Read (l Window))
  => RiverWindowV1MinimizeRequestedCb
windowMinimizeRequestedCb dataPtr window =
  withWindowId @l dataPtr window $ \windowId ->
    submitEvent @l dataPtr (RiverWMWindowMinimizeRequested windowId)

windowIdentifierCb
  :: forall l. (LayoutClass l Window, Read (l Window))
  => RiverWindowV1IdentifierCb
windowIdentifierCb dataPtr window identifier =
  withWindowId @l dataPtr window $ \windowId ->
    submitEvent @l dataPtr . RiverWMWindowIdentifier windowId =<< peekCString identifier

registerOutput
  :: forall l. (LayoutClass l Window, Read (l Window))
  => IORef (RiverWaylandRuntime l)
  -> Ptr ()
  -> Ptr RiverOutputV1
  -> IO RiverWMOutputId
registerOutput runtimeRef dataPtr output = do
  runtime <- readIORef runtimeRef
  case M.lookup output (riverWaylandOutputIds runtime) of
    Just outputId ->
      pure outputId
    Nothing -> do
      let outputId = RiverWMOutputId (riverWaylandNextOutputId runtime)
      installOutputListener @l runtimeRef output dataPtr
      modifyIORef' runtimeRef $ \runtime' ->
        runtime'
          { riverWaylandOutputs = M.insert outputId output (riverWaylandOutputs runtime')
          , riverWaylandOutputIds = M.insert output outputId (riverWaylandOutputIds runtime')
          , riverWaylandNextOutputId = riverWaylandNextOutputId runtime' + 1
          }
      installLayerShellForOutput @l runtimeRef dataPtr output
      pure outputId

installOutputListener
  :: forall l. (LayoutClass l Window, Read (l Window))
  => IORef (RiverWaylandRuntime l)
  -> Ptr RiverOutputV1
  -> Ptr ()
  -> IO ()
installOutputListener runtimeRef output dataPtr = do
  removedFun <- mkRiverOutputV1RemovedCb (outputRemovedCb @l)
  wlOutputFun <- mkRiverOutputV1WlOutputCb noopWord32
  positionFun <- mkRiverOutputV1PositionCb (outputPositionCb @l)
  dimensionsFun <- mkRiverOutputV1DimensionsCb (outputDimensionsCb @l)
  rememberCallbacks runtimeRef
    [ castFunPtr removedFun
    , castFunPtr wlOutputFun
    , castFunPtr positionFun
    , castFunPtr dimensionsFun
    ]
  let listener = RiverOutputV1Listener
        { riverOutputV1Removed = removedFun
        , riverOutputV1WlOutput = wlOutputFun
        , riverOutputV1Position = positionFun
        , riverOutputV1Dimensions = dimensionsFun
        }
  installListener runtimeRef listener $ \listenerPtr ->
    river_output_v1_add_listener output listenerPtr dataPtr

outputRemovedCb
  :: forall l. (LayoutClass l Window, Read (l Window))
  => RiverOutputV1RemovedCb
outputRemovedCb dataPtr output = do
  runtimeRef <- runtimeRefFromData @l dataPtr
  runtime <- readIORef runtimeRef
  case M.lookup output (riverWaylandOutputIds runtime) of
    Nothing ->
      pure ()
    Just outputId -> do
      submitEvent @l dataPtr (RiverWMOutputRemoved outputId)
      cleanupLayerShellOutput runtimeRef outputId output
      river_output_v1_destroy output
      modifyIORef' runtimeRef $ \runtime' ->
        runtime'
          { riverWaylandOutputs = M.delete outputId (riverWaylandOutputs runtime')
          , riverWaylandOutputIds = M.delete output (riverWaylandOutputIds runtime')
          }

installLayerShellForAllOutputs
  :: forall l. (LayoutClass l Window, Read (l Window))
  => IORef (RiverWaylandRuntime l)
  -> Ptr ()
  -> IO ()
installLayerShellForAllOutputs runtimeRef dataPtr = do
  runtime <- readIORef runtimeRef
  mapM_ (installLayerShellForOutput @l runtimeRef dataPtr) $
    M.elems (riverWaylandOutputs runtime)

installLayerShellForOutput
  :: forall l. (LayoutClass l Window, Read (l Window))
  => IORef (RiverWaylandRuntime l)
  -> Ptr ()
  -> Ptr RiverOutputV1
  -> IO ()
installLayerShellForOutput runtimeRef dataPtr output = do
  runtime <- readIORef runtimeRef
  case riverWaylandLayerShell runtime of
    Nothing ->
      pure ()
    Just layerShell ->
      unless (M.member output $ riverWaylandLayerOutputs runtime) $ do
        layerOutput <- river_layer_shell_v1_get_output layerShell output
        installLayerShellOutputListener @l runtimeRef layerOutput dataPtr
        let outputId = M.lookup output (riverWaylandOutputIds runtime)
        modifyIORef' runtimeRef $ \runtime' ->
          runtime'
            { riverWaylandLayerOutputs =
                M.insert output layerOutput (riverWaylandLayerOutputs runtime')
            , riverWaylandLayerOutputIds =
                maybe id (M.insert layerOutput) outputId (riverWaylandLayerOutputIds runtime')
            }

installLayerShellOutputListener
  :: forall l. (LayoutClass l Window, Read (l Window))
  => IORef (RiverWaylandRuntime l)
  -> Ptr RiverLayerShellOutputV1
  -> Ptr ()
  -> IO ()
installLayerShellOutputListener runtimeRef layerOutput dataPtr = do
  nonExclusiveAreaFun <- mkRiverLayerShellOutputV1NonExclusiveAreaCb (layerShellOutputNonExclusiveAreaCb @l)
  rememberCallbacks runtimeRef [castFunPtr nonExclusiveAreaFun]
  let listener = RiverLayerShellOutputV1Listener
        { riverLayerShellOutputV1NonExclusiveArea = nonExclusiveAreaFun
        }
  installListener runtimeRef listener $ \listenerPtr ->
    river_layer_shell_output_v1_add_listener layerOutput listenerPtr dataPtr

layerShellOutputNonExclusiveAreaCb
  :: forall l. (LayoutClass l Window, Read (l Window))
  => RiverLayerShellOutputV1NonExclusiveAreaCb
layerShellOutputNonExclusiveAreaCb dataPtr layerOutput x y width height = do
  runtimeRef <- runtimeRefFromData @l dataPtr
  runtime <- readIORef runtimeRef
  case M.lookup layerOutput (riverWaylandLayerOutputIds runtime) of
    Nothing ->
      pure ()
    Just outputId ->
      logLine $
        "xmonad-river: layer-shell non-exclusive area output="
          ++ show outputId
          ++ " rect="
          ++ show (x, y, width, height)

applyLayerShellDefaultOutput :: IORef (RiverWaylandRuntime l) -> IO ()
applyLayerShellDefaultOutput runtimeRef = do
  runtime <- readIORef runtimeRef
  case M.elems (riverWaylandLayerOutputs runtime) of
    [] ->
      pure ()
    layerOutput : _ ->
      river_layer_shell_output_v1_set_default layerOutput

cleanupLayerShellOutput
  :: IORef (RiverWaylandRuntime l)
  -> RiverWMOutputId
  -> Ptr RiverOutputV1
  -> IO ()
cleanupLayerShellOutput runtimeRef outputId output = do
  runtime <- readIORef runtimeRef
  mapM_ river_layer_shell_output_v1_destroy (M.lookup output $ riverWaylandLayerOutputs runtime)
  modifyIORef' runtimeRef $ \runtime' ->
    runtime'
      { riverWaylandLayerOutputs = M.delete output (riverWaylandLayerOutputs runtime')
      , riverWaylandLayerOutputIds =
          M.filter (/= outputId) (riverWaylandLayerOutputIds runtime')
      }

outputPositionCb
  :: forall l. (LayoutClass l Window, Read (l Window))
  => RiverOutputV1PositionCb
outputPositionCb dataPtr output x y =
  withOutputId @l dataPtr output $ \outputId ->
    submitEvent @l dataPtr (RiverWMOutputPosition outputId (fromIntegral x) (fromIntegral y))

outputDimensionsCb
  :: forall l. (LayoutClass l Window, Read (l Window))
  => RiverOutputV1DimensionsCb
outputDimensionsCb dataPtr output width height =
  withOutputId @l dataPtr output $ \outputId ->
    submitEvent @l dataPtr (RiverWMOutputDimensions outputId (fromIntegral width) (fromIntegral height))

registerSeat
  :: forall l. (LayoutClass l Window, Read (l Window))
  => IORef (RiverWaylandRuntime l)
  -> Ptr ()
  -> Ptr RiverSeatV1
  -> IO RiverWMSeatId
registerSeat runtimeRef dataPtr seat = do
  runtime <- readIORef runtimeRef
  case M.lookup seat (riverWaylandSeatIds runtime) of
    Just seatId ->
      pure seatId
    Nothing -> do
      let seatId = RiverWMSeatId (riverWaylandNextSeatId runtime)
      logLine $ "xmonad-river: registered seat " ++ show seatId
      installSeatListener @l runtimeRef seat dataPtr
      modifyIORef' runtimeRef $ \runtime' ->
        runtime'
          { riverWaylandSeats = M.insert seatId seat (riverWaylandSeats runtime')
          , riverWaylandSeatIds = M.insert seat seatId (riverWaylandSeatIds runtime')
          , riverWaylandNextSeatId = riverWaylandNextSeatId runtime' + 1
          }
      installLayerShellForSeat @l runtimeRef dataPtr seat
      installXkbBindingsForSeat @l runtimeRef dataPtr seat
      pure seatId

installXkbBindingsForAllSeats
  :: forall l. (LayoutClass l Window, Read (l Window))
  => IORef (RiverWaylandRuntime l)
  -> Ptr ()
  -> IO ()
installXkbBindingsForAllSeats runtimeRef dataPtr = do
  runtime <- readIORef runtimeRef
  mapM_ (installXkbBindingsForSeat @l runtimeRef dataPtr) $
    M.elems (riverWaylandSeats runtime)

installXkbBindingsForSeat
  :: forall l. (LayoutClass l Window, Read (l Window))
  => IORef (RiverWaylandRuntime l)
  -> Ptr ()
  -> Ptr RiverSeatV1
  -> IO ()
installXkbBindingsForSeat runtimeRef dataPtr seat = do
  runtime <- readIORef runtimeRef
  case riverWaylandXkbBindings runtime of
    Nothing ->
      logLine "xmonad-river: cannot install keybindings yet; river_xkb_bindings_v1 is unavailable"
    Just xkb -> do
      logLine $ "xmonad-river: installing " ++ show (length $ riverWaylandConfiguredKeyBindings runtime) ++ " keybindings for seat"
      mapM_ (installXkbBinding @l runtimeRef dataPtr xkb seat) $
        riverWaylandConfiguredKeyBindings runtime

installXkbBinding
  :: forall l. (LayoutClass l Window, Read (l Window))
  => IORef (RiverWaylandRuntime l)
  -> Ptr ()
  -> Ptr RiverXkbBindingsV1
  -> Ptr RiverSeatV1
  -> RiverWMWaylandKeyBinding l
  -> IO ()
installXkbBinding runtimeRef dataPtr xkb seat RiverWMWaylandKeyBinding{..} = do
  logLine $
    "xmonad-river: registering keybinding keysym="
      ++ show riverWMWaylandKeyKeysym
      ++ " modifiers="
      ++ show riverWMWaylandKeyModifiers
  binding <- river_xkb_bindings_v1_get_xkb_binding
    xkb
    seat
    riverWMWaylandKeyKeysym
    riverWMWaylandKeyModifiers
  installXkbBindingListener @l runtimeRef binding dataPtr
  modifyIORef' runtimeRef $ \runtime ->
    runtime
      { riverWaylandXkbBindingActions =
          M.insert
            binding
            (riverWMWaylandKeyKeysym, riverWMWaylandKeyModifiers, riverWMWaylandKeyAction)
            (riverWaylandXkbBindingActions runtime)
      }

installXkbBindingListener
  :: forall l. (LayoutClass l Window, Read (l Window))
  => IORef (RiverWaylandRuntime l)
  -> Ptr RiverXkbBindingV1
  -> Ptr ()
  -> IO ()
installXkbBindingListener runtimeRef binding dataPtr = do
  pressedFun <- mkRiverXkbBindingV1PressedCb (xkbBindingPressedCb @l)
  releasedFun <- mkRiverXkbBindingV1ReleasedCb noop2
  stopRepeatFun <- mkRiverXkbBindingV1StopRepeatCb noop2
  rememberCallbacks runtimeRef
    [ castFunPtr pressedFun
    , castFunPtr releasedFun
    , castFunPtr stopRepeatFun
    ]
  let listener = RiverXkbBindingV1Listener
        { riverXkbBindingV1Pressed = pressedFun
        , riverXkbBindingV1Released = releasedFun
        , riverXkbBindingV1StopRepeat = stopRepeatFun
        }
  installListener runtimeRef listener $ \listenerPtr ->
    river_xkb_binding_v1_add_listener binding listenerPtr dataPtr

xkbBindingPressedCb
  :: forall l. (LayoutClass l Window, Read (l Window))
  => RiverXkbBindingV1PressedCb
xkbBindingPressedCb dataPtr binding = do
  runtimeRef <- runtimeRefFromData @l dataPtr
  runtime <- readIORef runtimeRef
  case M.lookup binding (riverWaylandXkbBindingActions runtime) of
    Nothing ->
      pure ()
    Just (keysym, modifiers, action) -> do
      logLine $
        "xmonad-river: key pressed; queueing action keysym="
          ++ show keysym
          ++ " modifiers="
          ++ show modifiers
      writeIORef runtimeRef runtime
        { riverWaylandPendingActions =
            riverWaylandPendingActions runtime ++ [(keysym, modifiers, action)]
        }

drainPendingActions
  :: IORef (RiverWaylandRuntime l)
  -> IO [(Word32, RIVER_SEAT_V1_MODIFIERS, RiverWMWaylandAction l)]
drainPendingActions runtimeRef =
  atomicModifyIORef' runtimeRef $ \runtime ->
    (runtime { riverWaylandPendingActions = [] }, riverWaylandPendingActions runtime)

applyPendingActions
  :: IORef (RiverWaylandRuntime l)
  -> [(Word32, RIVER_SEAT_V1_MODIFIERS, RiverWMWaylandAction l)]
  -> IO ()
applyPendingActions runtimeRef =
  mapM_ $ \(keysym, modifiers, action) -> do
    logLine $
      "xmonad-river: applying key action keysym="
        ++ show keysym
        ++ " modifiers="
        ++ show modifiers
    runtime <- readIORef runtimeRef
    (requests, coreState') <- action (riverWaylandCoreState runtime)
    persistRiverWMState coreState'
    writeIORef runtimeRef runtime { riverWaylandCoreState = coreState' }
    mapM_ (applyRiverWMRequest runtimeRef) $
      filter (/= RiverWMManageDirty) requests

installSeatListener
  :: forall l. (LayoutClass l Window, Read (l Window))
  => IORef (RiverWaylandRuntime l)
  -> Ptr RiverSeatV1
  -> Ptr ()
  -> IO ()
installSeatListener runtimeRef seat dataPtr = do
  removedFun <- mkRiverSeatV1RemovedCb (seatRemovedCb @l)
  wlSeatFun <- mkRiverSeatV1WlSeatCb noopWord32
  pointerEnterFun <- mkRiverSeatV1PointerEnterCb (seatPointerEnterCb @l)
  pointerLeaveFun <- mkRiverSeatV1PointerLeaveCb noop2
  windowInteractionFun <- mkRiverSeatV1WindowInteractionCb noopSeatWindow
  shellSurfaceInteractionFun <- mkRiverSeatV1ShellSurfaceInteractionCb noopSeatShellSurface
  opDeltaFun <- mkRiverSeatV1OpDeltaCb noopSeatIntInt
  opReleaseFun <- mkRiverSeatV1OpReleaseCb noop2
  pointerPositionFun <- mkRiverSeatV1PointerPositionCb noopSeatIntInt
  rememberCallbacks runtimeRef
    [ castFunPtr removedFun
    , castFunPtr wlSeatFun
    , castFunPtr pointerEnterFun
    , castFunPtr pointerLeaveFun
    , castFunPtr windowInteractionFun
    , castFunPtr shellSurfaceInteractionFun
    , castFunPtr opDeltaFun
    , castFunPtr opReleaseFun
    , castFunPtr pointerPositionFun
    ]
  let listener = RiverSeatV1Listener
        { riverSeatV1Removed = removedFun
        , riverSeatV1WlSeat = wlSeatFun
        , riverSeatV1PointerEnter = pointerEnterFun
        , riverSeatV1PointerLeave = pointerLeaveFun
        , riverSeatV1WindowInteraction = windowInteractionFun
        , riverSeatV1ShellSurfaceInteraction = shellSurfaceInteractionFun
        , riverSeatV1OpDelta = opDeltaFun
        , riverSeatV1OpRelease = opReleaseFun
        , riverSeatV1PointerPosition = pointerPositionFun
        }
  installListener runtimeRef listener $ \listenerPtr ->
    river_seat_v1_add_listener seat listenerPtr dataPtr

seatRemovedCb
  :: forall l. (LayoutClass l Window, Read (l Window))
  => RiverSeatV1RemovedCb
seatRemovedCb dataPtr seat = do
  runtimeRef <- runtimeRefFromData @l dataPtr
  runtime <- readIORef runtimeRef
  case M.lookup seat (riverWaylandSeatIds runtime) of
    Nothing ->
      pure ()
    Just seatId -> do
      submitEvent @l dataPtr (RiverWMSeatRemoved seatId)
      cleanupLayerShellSeat runtimeRef seatId seat
      river_seat_v1_destroy seat
      modifyIORef' runtimeRef $ \runtime' ->
        runtime'
          { riverWaylandSeats = M.delete seatId (riverWaylandSeats runtime')
          , riverWaylandSeatIds = M.delete seat (riverWaylandSeatIds runtime')
          }

seatPointerEnterCb
  :: forall l. (LayoutClass l Window, Read (l Window))
  => RiverSeatV1PointerEnterCb
seatPointerEnterCb dataPtr seat window = do
  runtimeRef <- runtimeRefFromData @l dataPtr
  runtime <- readIORef runtimeRef
  case (M.lookup seat $ riverWaylandSeatIds runtime, M.lookup window $ riverWaylandWindowIds runtime) of
    (Just seatId, Just windowId) ->
      submitEvent @l dataPtr (RiverWMPointerEnter seatId windowId)
    _ ->
      pure ()

installLayerShellForAllSeats
  :: forall l. (LayoutClass l Window, Read (l Window))
  => IORef (RiverWaylandRuntime l)
  -> Ptr ()
  -> IO ()
installLayerShellForAllSeats runtimeRef dataPtr = do
  runtime <- readIORef runtimeRef
  mapM_ (installLayerShellForSeat @l runtimeRef dataPtr) $
    M.elems (riverWaylandSeats runtime)

installLayerShellForSeat
  :: forall l. (LayoutClass l Window, Read (l Window))
  => IORef (RiverWaylandRuntime l)
  -> Ptr ()
  -> Ptr RiverSeatV1
  -> IO ()
installLayerShellForSeat runtimeRef dataPtr seat = do
  runtime <- readIORef runtimeRef
  case riverWaylandLayerShell runtime of
    Nothing ->
      pure ()
    Just layerShell ->
      unless (M.member seat $ riverWaylandLayerSeats runtime) $ do
        layerSeat <- river_layer_shell_v1_get_seat layerShell seat
        installLayerShellSeatListener runtimeRef layerSeat dataPtr
        let seatId = M.lookup seat (riverWaylandSeatIds runtime)
        modifyIORef' runtimeRef $ \runtime' ->
          runtime'
            { riverWaylandLayerSeats =
                M.insert seat layerSeat (riverWaylandLayerSeats runtime')
            , riverWaylandLayerSeatIds =
                maybe id (M.insert layerSeat) seatId (riverWaylandLayerSeatIds runtime')
            }

installLayerShellSeatListener
  :: IORef (RiverWaylandRuntime l)
  -> Ptr RiverLayerShellSeatV1
  -> Ptr ()
  -> IO ()
installLayerShellSeatListener runtimeRef layerSeat dataPtr = do
  focusExclusiveFun <- mkRiverLayerShellSeatV1FocusExclusiveCb layerShellSeatFocusExclusiveCb
  focusNonExclusiveFun <- mkRiverLayerShellSeatV1FocusNonExclusiveCb layerShellSeatFocusNonExclusiveCb
  focusNoneFun <- mkRiverLayerShellSeatV1FocusNoneCb layerShellSeatFocusNoneCb
  rememberCallbacks runtimeRef
    [ castFunPtr focusExclusiveFun
    , castFunPtr focusNonExclusiveFun
    , castFunPtr focusNoneFun
    ]
  let listener = RiverLayerShellSeatV1Listener
        { riverLayerShellSeatV1FocusExclusive = focusExclusiveFun
        , riverLayerShellSeatV1FocusNonExclusive = focusNonExclusiveFun
        , riverLayerShellSeatV1FocusNone = focusNoneFun
        }
  installListener runtimeRef listener $ \listenerPtr ->
    river_layer_shell_seat_v1_add_listener layerSeat listenerPtr dataPtr

layerShellSeatFocusExclusiveCb :: RiverLayerShellSeatV1FocusExclusiveCb
layerShellSeatFocusExclusiveCb _ _ =
  logLine "xmonad-river: layer-shell focus exclusive"

layerShellSeatFocusNonExclusiveCb :: RiverLayerShellSeatV1FocusNonExclusiveCb
layerShellSeatFocusNonExclusiveCb _ _ =
  logLine "xmonad-river: layer-shell focus non-exclusive"

layerShellSeatFocusNoneCb :: RiverLayerShellSeatV1FocusNoneCb
layerShellSeatFocusNoneCb _ _ =
  logLine "xmonad-river: layer-shell focus none"

cleanupLayerShellSeat
  :: IORef (RiverWaylandRuntime l)
  -> RiverWMSeatId
  -> Ptr RiverSeatV1
  -> IO ()
cleanupLayerShellSeat runtimeRef seatId seat = do
  runtime <- readIORef runtimeRef
  mapM_ river_layer_shell_seat_v1_destroy (M.lookup seat $ riverWaylandLayerSeats runtime)
  modifyIORef' runtimeRef $ \runtime' ->
    runtime'
      { riverWaylandLayerSeats = M.delete seat (riverWaylandLayerSeats runtime')
      , riverWaylandLayerSeatIds =
          M.filter (/= seatId) (riverWaylandLayerSeatIds runtime')
      }

submitEvent
  :: forall l. (LayoutClass l Window, Read (l Window))
  => Ptr ()
  -> RiverWMEvent
  -> IO ()
submitEvent dataPtr event = do
  runtimeRef <- runtimeRefFromData @l dataPtr
  runtime <- readIORef runtimeRef
  (requests, coreState') <- handleRiverWMEvent event (riverWaylandCoreState runtime)
  persistRiverWMState coreState'
  writeIORef runtimeRef runtime { riverWaylandCoreState = coreState' }
  mapM_ (applyRiverWMRequest runtimeRef) requests
  flushRuntime runtimeRef

applyRiverWMRequest :: IORef (RiverWaylandRuntime l) -> RiverWMRequest -> IO ()
applyRiverWMRequest runtimeRef request =
  case request of
    RiverWMGetWindowNode windowId ->
      ensureWindowNode runtimeRef windowId
    RiverWMProposeDimensions windowId width height ->
      withWindow runtimeRef windowId $ \window ->
        river_window_v1_propose_dimensions window (dimensionToInt32 width) (dimensionToInt32 height)
    RiverWMSetTiled windowId edges ->
      withWindow runtimeRef windowId $ \window ->
        river_window_v1_set_tiled window (riverWMEdgesToProtocol edges)
    RiverWMFocusWindow seatId windowId ->
      withSeat runtimeRef seatId $ \seat ->
        withWindow runtimeRef windowId $ \window ->
          river_seat_v1_focus_window seat window
    RiverWMClearFocus seatId ->
      withSeat runtimeRef seatId river_seat_v1_clear_focus
    RiverWMPointerWarp seatId x y ->
      withSeat runtimeRef seatId $ \seat ->
        river_seat_v1_pointer_warp seat (positionToInt32 x) (positionToInt32 y)
    RiverWMSetPosition windowId x y ->
      withNode runtimeRef windowId $ \node ->
        river_node_v1_set_position node (positionToInt32 x) (positionToInt32 y)
    RiverWMSetBorders windowId edges width (RiverWMColor red green blue alpha) ->
      withWindow runtimeRef windowId $ \window ->
        river_window_v1_set_borders window (riverWMEdgesToProtocol edges) (fromIntegral width) red green blue alpha
    RiverWMShowWindow windowId ->
      withWindow runtimeRef windowId river_window_v1_show
    RiverWMHideWindow windowId ->
      withWindow runtimeRef windowId river_window_v1_hide
    RiverWMCloseWindow windowId ->
      withWindow runtimeRef windowId river_window_v1_close
    RiverWMFullscreenWindow windowId outputId ->
      withWindow runtimeRef windowId $ \window -> do
        runtime <- readIORef runtimeRef
        river_window_v1_fullscreen window $
          maybe nullPtr (\output -> M.findWithDefault nullPtr output $ riverWaylandOutputs runtime) outputId
    RiverWMExitFullscreenWindow windowId ->
      withWindow runtimeRef windowId river_window_v1_exit_fullscreen
    RiverWMInformWindowFullscreen windowId ->
      withWindow runtimeRef windowId river_window_v1_inform_fullscreen
    RiverWMInformWindowNotFullscreen windowId ->
      withWindow runtimeRef windowId river_window_v1_inform_not_fullscreen
    RiverWMPlaceWindowTop windowId ->
      withNode runtimeRef windowId river_node_v1_place_top
    RiverWMManageDirty ->
      withWindowManager runtimeRef river_window_manager_v1_manage_dirty
    RiverWMManageFinish -> do
      enablePendingXkbBindings runtimeRef
      withWindowManager runtimeRef river_window_manager_v1_manage_finish
    RiverWMRenderFinish ->
      withWindowManager runtimeRef river_window_manager_v1_render_finish

enablePendingXkbBindings :: IORef (RiverWaylandRuntime l) -> IO ()
enablePendingXkbBindings runtimeRef = do
  runtime <- readIORef runtimeRef
  let bindings = M.keysSet (riverWaylandXkbBindingActions runtime)
      pending = S.toList $ bindings `S.difference` riverWaylandEnabledXkbBindings runtime
  unless (null pending) $
    logLine $ "xmonad-river: enabling pending keybindings=" ++ show (length pending)
  mapM_ river_xkb_binding_v1_enable pending
  modifyIORef' runtimeRef $ \runtime' ->
    runtime'
      { riverWaylandEnabledXkbBindings =
          riverWaylandEnabledXkbBindings runtime' `S.union` S.fromList pending
      }

ensureWindowNode :: IORef (RiverWaylandRuntime l) -> RiverWMWindowId -> IO ()
ensureWindowNode runtimeRef windowId = do
  runtime <- readIORef runtimeRef
  unless (M.member windowId (riverWaylandNodes runtime)) $
    case M.lookup windowId (riverWaylandWindows runtime) of
      Nothing ->
        pure ()
      Just window -> do
        node <- river_window_v1_get_node window
        modifyIORef' runtimeRef $ \runtime' ->
          runtime' { riverWaylandNodes = M.insert windowId node (riverWaylandNodes runtime') }

cleanupWindow
  :: IORef (RiverWaylandRuntime l)
  -> RiverWMWindowId
  -> Ptr RiverWindowV1
  -> IO ()
cleanupWindow runtimeRef windowId window = do
  runtime <- readIORef runtimeRef
  mapM_ river_node_v1_destroy (M.lookup windowId $ riverWaylandNodes runtime)
  river_window_v1_destroy window
  modifyIORef' runtimeRef $ \runtime' ->
    runtime'
      { riverWaylandWindows = M.delete windowId (riverWaylandWindows runtime')
      , riverWaylandWindowIds = M.delete window (riverWaylandWindowIds runtime')
      , riverWaylandNodes = M.delete windowId (riverWaylandNodes runtime')
      }

withWindowManager :: IORef (RiverWaylandRuntime l) -> (Ptr RiverWindowManagerV1 -> IO ()) -> IO ()
withWindowManager runtimeRef action = do
  runtime <- readIORef runtimeRef
  mapM_ action (riverWaylandManager runtime)

withWindow :: IORef (RiverWaylandRuntime l) -> RiverWMWindowId -> (Ptr RiverWindowV1 -> IO ()) -> IO ()
withWindow runtimeRef windowId action = do
  runtime <- readIORef runtimeRef
  mapM_ action (M.lookup windowId $ riverWaylandWindows runtime)

withWindowId
  :: forall l. (LayoutClass l Window, Read (l Window))
  => Ptr ()
  -> Ptr RiverWindowV1
  -> (RiverWMWindowId -> IO ())
  -> IO ()
withWindowId dataPtr window action = do
  runtimeRef <- runtimeRefFromData @l dataPtr
  runtime <- readIORef runtimeRef
  mapM_ action (M.lookup window $ riverWaylandWindowIds runtime)

withNode :: IORef (RiverWaylandRuntime l) -> RiverWMWindowId -> (Ptr RiverNodeV1 -> IO ()) -> IO ()
withNode runtimeRef windowId action = do
  ensureWindowNode runtimeRef windowId
  runtime <- readIORef runtimeRef
  mapM_ action (M.lookup windowId $ riverWaylandNodes runtime)

withSeat :: IORef (RiverWaylandRuntime l) -> RiverWMSeatId -> (Ptr RiverSeatV1 -> IO ()) -> IO ()
withSeat runtimeRef seatId action = do
  runtime <- readIORef runtimeRef
  mapM_ action (M.lookup seatId $ riverWaylandSeats runtime)

withOutputId
  :: forall l. (LayoutClass l Window, Read (l Window))
  => Ptr ()
  -> Ptr RiverOutputV1
  -> (RiverWMOutputId -> IO ())
  -> IO ()
withOutputId dataPtr output action = do
  runtimeRef <- runtimeRefFromData @l dataPtr
  runtime <- readIORef runtimeRef
  mapM_ action (M.lookup output $ riverWaylandOutputIds runtime)

installListener
  :: Storable listener
  => IORef (RiverWaylandRuntime l)
  -> listener
  -> (Ptr listener -> IO CInt)
  -> IO ()
installListener runtimeRef listener addListener = do
  listenerPtr <- malloc
  poke listenerPtr listener
  result <- addListener listenerPtr
  when (result < 0) $
    logLine "xmonad-river: failed to add Wayland listener"
  modifyIORef' runtimeRef $ \runtime ->
    runtime { riverWaylandListenerPtrs = castPtr listenerPtr : riverWaylandListenerPtrs runtime }

rememberCallbacks :: IORef (RiverWaylandRuntime l) -> [FunPtr ()] -> IO ()
rememberCallbacks runtimeRef callbacks =
  modifyIORef' runtimeRef $ \runtime ->
    runtime { riverWaylandCallbackPtrs = callbacks ++ riverWaylandCallbackPtrs runtime }

flushRuntime :: IORef (RiverWaylandRuntime l) -> IO ()
flushRuntime runtimeRef = do
  display <- riverWaylandDisplay <$> readIORef runtimeRef
  void $ wl_display_flush display

runtimeRefFromData :: Ptr () -> IO (IORef (RiverWaylandRuntime l))
runtimeRefFromData =
  deRefStablePtr . castPtrToStablePtr

setShouldExit :: Ptr () -> IO ()
setShouldExit dataPtr = do
  runtimeRef <- runtimeRefFromData dataPtr
  modifyIORef' runtimeRef $ \runtime ->
    runtime { riverWaylandShouldExit = True }

withMaybeCString :: Maybe String -> (CString -> IO a) -> IO a
withMaybeCString Nothing action =
  action nullPtr
withMaybeCString (Just value) action =
  withCString value action

maybePeekCString :: CString -> IO (Maybe String)
maybePeekCString string
  | string == nullPtr = pure Nothing
  | otherwise = Just <$> peekCString string

logLine :: String -> IO ()
logLine message = do
  putStrLn message
  hFlush stdout

riverWMEdgesToProtocol :: RiverWMEdges -> RIVER_WINDOW_V1_EDGES
riverWMEdgesToProtocol (RiverWMEdges edges) =
  edges

dimensionToInt32 :: Dimension -> Int32
dimensionToInt32 =
  fromIntegral

positionToInt32 :: Position -> Int32
positionToInt32 =
  fromIntegral

noop2 :: Ptr () -> Ptr a -> IO ()
noop2 _ _ =
  pure ()

noop6 :: Ptr () -> Ptr a -> Int32 -> Int32 -> Int32 -> Int32 -> IO ()
noop6 _ _ _ _ _ _ =
  pure ()

noopCString :: Ptr () -> Ptr a -> CString -> IO ()
noopCString _ _ _ =
  pure ()

noopParent :: Ptr () -> Ptr RiverWindowV1 -> Ptr RiverWindowV1 -> IO ()
noopParent _ _ _ =
  pure ()

noopWord32 :: Ptr () -> Ptr a -> Word32 -> IO ()
noopWord32 _ _ _ =
  pure ()

noopInt32 :: Ptr () -> Ptr a -> Int32 -> IO ()
noopInt32 _ _ _ =
  pure ()

noopWindowSeat :: Ptr () -> Ptr RiverWindowV1 -> Ptr RiverSeatV1 -> IO ()
noopWindowSeat _ _ _ =
  pure ()

noopWindowSeatWord32 :: Ptr () -> Ptr RiverWindowV1 -> Ptr RiverSeatV1 -> Word32 -> IO ()
noopWindowSeatWord32 _ _ _ _ =
  pure ()

noopWindowOutput :: Ptr () -> Ptr RiverWindowV1 -> Ptr RiverOutputV1 -> IO ()
noopWindowOutput _ _ _ =
  pure ()

noopWindowIntInt :: Ptr () -> Ptr RiverWindowV1 -> Int32 -> Int32 -> IO ()
noopWindowIntInt _ _ _ _ =
  pure ()

noopSeatWindow :: Ptr () -> Ptr RiverSeatV1 -> Ptr RiverWindowV1 -> IO ()
noopSeatWindow _ _ _ =
  pure ()

noopSeatShellSurface :: Ptr () -> Ptr RiverSeatV1 -> Ptr RiverShellSurfaceV1 -> IO ()
noopSeatShellSurface _ _ _ =
  pure ()

noopSeatIntInt :: Ptr () -> Ptr RiverSeatV1 -> Int32 -> Int32 -> IO ()
noopSeatIntInt _ _ _ _ =
  pure ()
