{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE NamedFieldPuns #-}
{-# LANGUAGE RecordWildCards #-}
{-# LANGUAGE ScopedTypeVariables #-}

-----------------------------------------------------------------------------

-----------------------------------------------------------------------------

-- |
-- Module      :  XMonad.River.WindowManager
-- Copyright   :  (c) The xmonad contributors
-- License     :  BSD3-style (see LICENSE)
--
-- Maintainer  :  xmonad@haskell.org
-- Stability   :  experimental
-- Portability :  not portable
--
-- Experimental core for using xmonad as a river 0.4-style external window
-- manager.
--
-- River's non-monolithic protocol gives an external client stable window
-- objects, output geometry, and double-buffered manage/render phases.  That is
-- a much closer fit for xmonad's real model than the old river layout-generator
-- protocol: windows can live in a 'W.StackSet', outputs can be xinerama
-- screens, and layouts can hide windows by omitting them from 'runLayout'.
--
-- This module is intentionally transport agnostic.  A Wayland frontend should
-- translate @river_window_management_v1@ events into 'RiverWMEvent' values and
-- translate 'RiverWMRequest' values into protocol requests.
module XMonad.River.WindowManager
  ( RiverWMWindowId (..),
    RiverWMOutputId (..),
    RiverWMSeatId (..),
    RiverWMEdges (..),
    riverWMNoEdges,
    riverWMEdgeTop,
    riverWMEdgeBottom,
    riverWMEdgeLeft,
    riverWMEdgeRight,
    riverWMAllEdges,
    RiverWMColor (..),
    RiverWMConfig (..),
    RiverWMEvent (..),
    RiverWMRequest (..),
    RiverWMOutputState (..),
    RiverWMWindowState (..),
    RiverWMState (..),
    defaultRiverWMConfig,
    initialRiverWMState,
    initialRiverWMStateWithDirectories,
    handleRiverWMEvent,
    handleRiverWMLayoutMessage,
    modifyRiverWMStackSet,
    modifyRiverWMStackSetAndWarpPointer,
    persistRiverWMState,
    runRiverWMManageSequence,
    runRiverWMRenderSequence,
  )
where

import Control.Exception (IOException, catch)
import Data.Bits ((.|.))
import qualified Data.List as L
import qualified Data.Map.Strict as M
import Data.Maybe (mapMaybe)
import qualified Data.Set as S
import Data.Word (Word32)
import Foreign.Ptr (nullPtr)
import Graphics.X11.Xlib
import System.Directory (createDirectoryIfMissing, renameFile)
import System.Environment (lookupEnv)
import System.FilePath ((</>))
import System.IO (IOMode (ReadMode), hGetContents, withFile)
import XMonad.Core
import qualified XMonad.StackSet as W

newtype RiverWMWindowId = RiverWMWindowId Word32
  deriving (Eq, Ord, Read, Show)

newtype RiverWMOutputId = RiverWMOutputId Word32
  deriving (Eq, Ord, Read, Show)

newtype RiverWMSeatId = RiverWMSeatId Word32
  deriving (Eq, Ord, Read, Show)

-- | Bitfield matching @river_window_v1.edges@.
newtype RiverWMEdges = RiverWMEdges Word32
  deriving (Eq, Ord, Read, Show)

riverWMNoEdges, riverWMEdgeTop, riverWMEdgeBottom, riverWMEdgeLeft, riverWMEdgeRight, riverWMAllEdges :: RiverWMEdges
riverWMNoEdges = RiverWMEdges 0
riverWMEdgeTop = RiverWMEdges 1
riverWMEdgeBottom = RiverWMEdges 2
riverWMEdgeLeft = RiverWMEdges 4
riverWMEdgeRight = RiverWMEdges 8
riverWMAllEdges = RiverWMEdges 15

data RiverWMColor = RiverWMColor !Word32 !Word32 !Word32 !Word32
  deriving (Eq, Read, Show)

data RiverWMConfig l = RiverWMConfig
  { riverWMLayoutHook :: !(l Window),
    riverWMWorkspaces :: ![WorkspaceId],
    riverWMFocusFollowsPointer :: !Bool,
    riverWMMouseFollowsFocus :: !Bool,
    riverWMBorderWidth :: !Int,
    riverWMFocusedBorderColor :: !RiverWMColor,
    riverWMUnfocusedBorderColor :: !RiverWMColor
  }

data RiverWMEvent
  = RiverWMOutputCreated !RiverWMOutputId
  | RiverWMOutputRemoved !RiverWMOutputId
  | RiverWMOutputPosition !RiverWMOutputId !Position !Position
  | RiverWMOutputDimensions !RiverWMOutputId !Dimension !Dimension
  | RiverWMSeatCreated !RiverWMSeatId
  | RiverWMSeatRemoved !RiverWMSeatId
  | RiverWMWindowCreated !RiverWMWindowId
  | RiverWMWindowClosed !RiverWMWindowId
  | RiverWMWindowDimensions !RiverWMWindowId !Dimension !Dimension
  | RiverWMWindowAppId !RiverWMWindowId !(Maybe String)
  | RiverWMWindowTitle !RiverWMWindowId !(Maybe String)
  | RiverWMWindowIdentifier !RiverWMWindowId !String
  | RiverWMWindowFullscreenRequested !RiverWMWindowId !(Maybe RiverWMOutputId)
  | RiverWMWindowExitFullscreenRequested !RiverWMWindowId
  | RiverWMWindowMinimizeRequested !RiverWMWindowId
  | RiverWMPointerEnter !RiverWMSeatId !RiverWMWindowId
  | RiverWMManageStart
  | RiverWMRenderStart
  deriving (Eq, Show)

-- | A transport-neutral request vocabulary.  Most constructors map one-to-one
-- to requests in @river-window-management-v1@, except node operations are
-- window keyed so a thin frontend can keep the object-id mapping local.
data RiverWMRequest
  = RiverWMGetWindowNode !RiverWMWindowId
  | RiverWMProposeDimensions !RiverWMWindowId !Dimension !Dimension
  | RiverWMSetTiled !RiverWMWindowId !RiverWMEdges
  | RiverWMFocusWindow !RiverWMSeatId !RiverWMWindowId
  | RiverWMClearFocus !RiverWMSeatId
  | RiverWMPointerWarp !RiverWMSeatId !Position !Position
  | RiverWMSetPosition !RiverWMWindowId !Position !Position
  | RiverWMSetBorders !RiverWMWindowId !RiverWMEdges !Int !RiverWMColor
  | RiverWMShowWindow !RiverWMWindowId
  | RiverWMHideWindow !RiverWMWindowId
  | RiverWMCloseWindow !RiverWMWindowId
  | RiverWMFullscreenWindow !RiverWMWindowId !(Maybe RiverWMOutputId)
  | RiverWMExitFullscreenWindow !RiverWMWindowId
  | RiverWMInformWindowFullscreen !RiverWMWindowId
  | RiverWMInformWindowNotFullscreen !RiverWMWindowId
  | RiverWMPlaceWindowTop !RiverWMWindowId
  | RiverWMManageDirty
  | RiverWMManageFinish
  | RiverWMRenderFinish
  deriving (Eq, Show)

data RiverWMOutputState = RiverWMOutputState
  { riverWMOutputPosition :: !(Maybe (Position, Position)),
    riverWMOutputDimensions :: !(Maybe (Dimension, Dimension))
  }
  deriving (Eq, Show)

data RiverWMWindowState = RiverWMWindowState
  { riverWMWindowXWindow :: !Window,
    riverWMWindowDimensions :: !(Maybe (Dimension, Dimension)),
    riverWMWindowDesired :: !(Maybe Rectangle),
    riverWMWindowAppId :: !(Maybe String),
    riverWMWindowTitle :: !(Maybe String),
    riverWMWindowIdentifier :: !(Maybe String),
    riverWMWindowFullscreen :: !Bool
  }
  deriving (Eq, Show)

data RiverWMState l = RiverWMState
  { riverWMConfig :: !(RiverWMConfig l),
    riverWMStackSet :: !(W.StackSet WorkspaceId (l Window) Window RiverWMOutputId ScreenDetail),
    riverWMOutputs :: !(M.Map RiverWMOutputId RiverWMOutputState),
    riverWMSeats :: !(S.Set RiverWMSeatId),
    riverWMWindows :: !(M.Map RiverWMWindowId RiverWMWindowState),
    riverWMWindowIds :: !(M.Map Window RiverWMWindowId),
    riverWMRenderList :: ![RiverWMWindowId],
    riverWMLastFocusedWindow :: !(Maybe RiverWMWindowId),
    riverWMPointerFocusSeats :: !(S.Set RiverWMSeatId),
    riverWMForcePointerWarp :: !Bool,
    riverWMXState :: !XState,
    riverWMDirectories :: !Directories
  }

defaultRiverWMConfig :: l Window -> RiverWMConfig l
defaultRiverWMConfig layout =
  RiverWMConfig
    { riverWMLayoutHook = layout,
      riverWMWorkspaces = map show [(1 :: Int) .. 9],
      riverWMFocusFollowsPointer = True,
      riverWMMouseFollowsFocus = False,
      riverWMBorderWidth = 0,
      riverWMFocusedBorderColor = RiverWMColor maxBound maxBound maxBound maxBound,
      riverWMUnfocusedBorderColor = RiverWMColor 0 0 0 maxBound
    }

initialRiverWMState ::
  (LayoutClass l Window, Read (l Window)) =>
  RiverWMConfig l ->
  IO (RiverWMState l)
initialRiverWMState config = do
  dirs <- getDirectories
  pure $ initialRiverWMStateWithDirectories dirs config

initialRiverWMStateWithDirectories ::
  (LayoutClass l Window, Read (l Window)) =>
  Directories ->
  RiverWMConfig l ->
  RiverWMState l
initialRiverWMStateWithDirectories dirs config@RiverWMConfig {riverWMLayoutHook} =
  RiverWMState
    { riverWMConfig = config,
      riverWMStackSet = initialStackSet config,
      riverWMOutputs = M.empty,
      riverWMSeats = S.empty,
      riverWMWindows = M.empty,
      riverWMWindowIds = M.empty,
      riverWMRenderList = [],
      riverWMLastFocusedWindow = Nothing,
      riverWMPointerFocusSeats = S.empty,
      riverWMForcePointerWarp = False,
      riverWMXState = emptyRiverWMXState dirs riverWMLayoutHook,
      riverWMDirectories = dirs
    }

handleRiverWMEvent ::
  (LayoutClass l Window, Read (l Window)) =>
  RiverWMEvent ->
  RiverWMState l ->
  IO ([RiverWMRequest], RiverWMState l)
handleRiverWMEvent event state =
  case event of
    RiverWMOutputCreated output ->
      pure ([], rebuildRiverWMScreens $ updateOutput output id state)
    RiverWMOutputRemoved output ->
      pure ([], rebuildRiverWMScreens state {riverWMOutputs = M.delete output (riverWMOutputs state)})
    RiverWMOutputPosition output x y ->
      pure ([], rebuildRiverWMScreens $ updateOutput output (\o -> o {riverWMOutputPosition = Just (x, y)}) state)
    RiverWMOutputDimensions output width height ->
      pure ([], rebuildRiverWMScreens $ updateOutput output (\o -> o {riverWMOutputDimensions = Just (width, height)}) state)
    RiverWMSeatCreated seat ->
      pure ([], state {riverWMSeats = S.insert seat (riverWMSeats state)})
    RiverWMSeatRemoved seat ->
      pure ([], state {riverWMSeats = S.delete seat (riverWMSeats state)})
    RiverWMWindowCreated windowId ->
      pure $ addRiverWMWindow windowId state
    RiverWMWindowClosed windowId ->
      pure ([], removeRiverWMWindow windowId state)
    RiverWMWindowDimensions windowId width height ->
      pure ([], updateWindow windowId (\w -> w {riverWMWindowDimensions = Just (width, height)}) state)
    RiverWMWindowAppId windowId appId ->
      pure ([], updateWindow windowId (\w -> w {riverWMWindowAppId = appId}) state)
    RiverWMWindowTitle windowId title ->
      pure ([], updateWindow windowId (\w -> w {riverWMWindowTitle = title}) state)
    RiverWMWindowIdentifier windowId identifier -> do
      let state' = updateWindow windowId (\w -> w {riverWMWindowIdentifier = Just identifier}) state
      restored <- restoreRiverWMWindowWorkspace windowId identifier state'
      persistRiverWMState restored
      pure ([RiverWMManageDirty], restored)
    RiverWMWindowFullscreenRequested windowId outputId ->
      pure
        ( RiverWMFullscreenWindow windowId outputId : RiverWMInformWindowFullscreen windowId : [RiverWMManageDirty],
          updateWindow windowId (\w -> w {riverWMWindowFullscreen = True}) state
        )
    RiverWMWindowExitFullscreenRequested windowId ->
      pure
        ( [ RiverWMExitFullscreenWindow windowId,
            RiverWMInformWindowNotFullscreen windowId,
            RiverWMManageDirty
          ],
          updateWindow windowId (\w -> w {riverWMWindowFullscreen = False}) state
        )
    RiverWMWindowMinimizeRequested _ ->
      pure ([], state)
    RiverWMPointerEnter seat windowId ->
      pure $ focusRiverWMWindowIfConfigured seat windowId state
    RiverWMManageStart ->
      runRiverWMManageSequence state
    RiverWMRenderStart ->
      pure $ runRiverWMRenderSequence state

handleRiverWMLayoutMessage ::
  (LayoutClass l Window, Message m, Read (l Window)) =>
  m ->
  RiverWMState l ->
  IO ([RiverWMRequest], RiverWMState l)
handleRiverWMLayoutMessage message state@RiverWMState {riverWMStackSet} = do
  let currentWorkspace = W.workspace (W.current riverWMStackSet)
      layout = W.layout currentWorkspace
      conf = riverWMXConf (riverWMDirectories state) layout
      xState =
        (riverWMXState state)
          { windowset = toCoreWindowSet riverWMStackSet,
            mapped = S.fromList (W.allWindows riverWMStackSet)
          }

  (updatedLayout, xState') <- runX conf xState $ handleMessage layout (SomeMessage message)

  pure $ case updatedLayout of
    Nothing ->
      ([], state {riverWMXState = xState'})
    Just layout' ->
      ( [RiverWMManageDirty],
        state
          { riverWMStackSet = replaceWorkspaceLayout (W.tag currentWorkspace) layout' riverWMStackSet,
            riverWMXState = xState'
          }
      )

modifyRiverWMStackSet ::
  ( W.StackSet WorkspaceId (l Window) Window RiverWMOutputId ScreenDetail ->
    W.StackSet WorkspaceId (l Window) Window RiverWMOutputId ScreenDetail
  ) ->
  RiverWMState l ->
  ([RiverWMRequest], RiverWMState l)
modifyRiverWMStackSet f state@RiverWMState {riverWMStackSet} =
  ([RiverWMManageDirty], state {riverWMStackSet = f riverWMStackSet})

modifyRiverWMStackSetAndWarpPointer ::
  ( W.StackSet WorkspaceId (l Window) Window RiverWMOutputId ScreenDetail ->
    W.StackSet WorkspaceId (l Window) Window RiverWMOutputId ScreenDetail
  ) ->
  RiverWMState l ->
  ([RiverWMRequest], RiverWMState l)
modifyRiverWMStackSetAndWarpPointer f state =
  let (requests, state') = modifyRiverWMStackSet f state
   in (requests, state' {riverWMForcePointerWarp = True})

runRiverWMManageSequence ::
  (LayoutClass l Window, Read (l Window)) =>
  RiverWMState l ->
  IO ([RiverWMRequest], RiverWMState l)
runRiverWMManageSequence state0 = do
  (layoutRequests, state1) <- layoutVisibleScreens state0
  let (focusRequests, state2) = riverWMFocusRequests state1
  pure (layoutRequests ++ focusRequests ++ [RiverWMManageFinish], state2)

runRiverWMRenderSequence :: RiverWMState l -> ([RiverWMRequest], RiverWMState l)
runRiverWMRenderSequence state@RiverWMState {riverWMConfig, riverWMWindows, riverWMRenderList, riverWMStackSet, riverWMWindowIds} =
  (concatMap renderWindow (M.toAscList riverWMWindows) ++ stackRequests ++ [RiverWMRenderFinish], state)
  where
    renderWindow (windowId, RiverWMWindowState {riverWMWindowDesired, riverWMWindowDimensions}) =
      case (riverWMWindowDesired, riverWMWindowDimensions) of
        (Just (Rectangle x y _ _), Just _) ->
          [ RiverWMSetBorders windowId riverWMAllEdges (riverWMBorderWidth riverWMConfig) (borderColor windowId),
            RiverWMSetPosition windowId x y,
            RiverWMShowWindow windowId
          ]
        _ ->
          [RiverWMHideWindow windowId]

    focusedWindowId =
      W.peek riverWMStackSet >>= (`M.lookup` riverWMWindowIds)

    borderColor windowId
      | Just windowId == focusedWindowId = riverWMFocusedBorderColor riverWMConfig
      | otherwise = riverWMUnfocusedBorderColor riverWMConfig

    stackRequests =
      map RiverWMPlaceWindowTop $
        reverse $
          filter isRenderable riverWMRenderList

    isRenderable windowId =
      case M.lookup windowId riverWMWindows of
        Just RiverWMWindowState {riverWMWindowDesired = Just _, riverWMWindowDimensions = Just _} -> True
        _ -> False

layoutVisibleScreens ::
  (LayoutClass l Window, Read (l Window)) =>
  RiverWMState l ->
  IO ([RiverWMRequest], RiverWMState l)
layoutVisibleScreens state0@RiverWMState {riverWMStackSet} = do
  (requests, stackSet', desiredRects, renderList, xState') <-
    L.foldl' layoutScreen (pure ([], riverWMStackSet, M.empty, [], riverWMXState state0)) visibleScreens

  let windows' = M.mapWithKey (setDesired desiredRects) (riverWMWindows state0)

  pure
    ( requests,
      state0
        { riverWMStackSet = stackSet',
          riverWMWindows = windows',
          riverWMRenderList = renderList,
          riverWMXState = xState'
        }
    )
  where
    visibleOutputIds = S.fromList $ map fst $ usableOutputs state0
    visibleScreens =
      filter ((`S.member` visibleOutputIds) . W.screen) $
        W.current riverWMStackSet : W.visible riverWMStackSet

    setDesired desiredRects windowId windowState =
      windowState {riverWMWindowDesired = M.lookup windowId desiredRects}

    layoutScreen action screen = do
      (requests, stackSet, desiredRects, renderList, xState) <- action
      let workspace = W.workspace screen
          layout = W.layout workspace
          rect = screenRect (W.screenDetail screen)
          tiledStack =
            W.stack workspace
              >>= W.filter (`M.notMember` W.floating stackSet)
          conf = riverWMXConf (riverWMDirectories state0) layout
          xStateForLayout =
            xState
              { windowset = toCoreWindowSet stackSet,
                mapped = S.fromList (W.allWindows stackSet)
              }

      ((laidOut, newLayout), xState') <-
        runX conf xStateForLayout $
          runLayout workspace {W.stack = tiledStack} rect

      let layout' = maybe layout id newLayout
          stackSet' = replaceWorkspaceLayout (W.tag workspace) layout' stackSet
          floated =
            [ (window, scaleRationalRect rect rationalRect)
            | window <- W.integrate' (W.stack workspace),
              Just rationalRect <- [M.lookup window (W.floating stackSet)]
            ]
          windowRects = map toWindowRect (floated ++ laidOut)
          rects = map snd windowRects
          requests' = concatMap (uncurry $ manageWindow rects) windowRects
          desiredRects' = L.foldl' (\m (windowId, windowRect) -> M.insert windowId windowRect m) desiredRects windowRects
          renderList' = renderList ++ map fst windowRects

      pure (requests ++ requests', stackSet', desiredRects', renderList', xState')

    toWindowRect (window, rect) =
      (xWindowToRiverWMWindowId state0 window, rect)

    manageWindow rects windowId rect@(Rectangle _ _ width height) =
      [ RiverWMProposeDimensions windowId width height,
        RiverWMSetTiled windowId (tiledEdges rect rects)
      ]

riverWMFocusRequests :: RiverWMState l -> ([RiverWMRequest], RiverWMState l)
riverWMFocusRequests state@RiverWMState {riverWMConfig, riverWMSeats, riverWMStackSet, riverWMWindowIds, riverWMWindows, riverWMLastFocusedWindow, riverWMPointerFocusSeats, riverWMForcePointerWarp} =
  case focusedWindowId of
    Nothing ->
      ( map RiverWMClearFocus seats,
        state
          { riverWMLastFocusedWindow = Nothing,
            riverWMPointerFocusSeats = S.empty,
            riverWMForcePointerWarp = False
          }
      )
    Just windowId ->
      ( map (`RiverWMFocusWindow` windowId) seats ++ pointerWarpRequests windowId,
        state
          { riverWMLastFocusedWindow = Just windowId,
            riverWMPointerFocusSeats = S.empty,
            riverWMForcePointerWarp = False
          }
      )
  where
    seats = S.toList riverWMSeats
    focusedWindowId = W.peek riverWMStackSet >>= (`M.lookup` riverWMWindowIds)

    pointerWarpRequests windowId
      | not (riverWMMouseFollowsFocus riverWMConfig) = []
      | not riverWMForcePointerWarp && Just windowId == riverWMLastFocusedWindow = []
      | otherwise =
          case M.lookup windowId riverWMWindows >>= riverWMWindowDesired of
            Nothing -> []
            Just rect ->
              [ RiverWMPointerWarp seat x y
              | seat <- seats,
                seat `S.notMember` riverWMPointerFocusSeats,
                let (x, y) = rectCenterPosition rect
              ]

addRiverWMWindow :: RiverWMWindowId -> RiverWMState l -> ([RiverWMRequest], RiverWMState l)
addRiverWMWindow windowId state@RiverWMState {riverWMWindows}
  | M.member windowId riverWMWindows = ([], state)
  | otherwise =
      let xWindow = syntheticXWindow windowId
          windowState =
            RiverWMWindowState
              { riverWMWindowXWindow = xWindow,
                riverWMWindowDimensions = Nothing,
                riverWMWindowDesired = Nothing,
                riverWMWindowAppId = Nothing,
                riverWMWindowTitle = Nothing,
                riverWMWindowIdentifier = Nothing,
                riverWMWindowFullscreen = False
              }
       in ( [RiverWMGetWindowNode windowId],
            state
              { riverWMStackSet = W.insertUp xWindow (riverWMStackSet state),
                riverWMWindows = M.insert windowId windowState riverWMWindows,
                riverWMWindowIds = M.insert xWindow windowId (riverWMWindowIds state)
              }
          )

focusRiverWMWindowIfConfigured :: RiverWMSeatId -> RiverWMWindowId -> RiverWMState l -> ([RiverWMRequest], RiverWMState l)
focusRiverWMWindowIfConfigured seat windowId state@RiverWMState {riverWMConfig, riverWMWindows, riverWMPointerFocusSeats} =
  case M.lookup windowId riverWMWindows of
    Just RiverWMWindowState {riverWMWindowXWindow}
      | riverWMFocusFollowsPointer riverWMConfig ->
          modifyRiverWMStackSet (W.focusWindow riverWMWindowXWindow) $
            state {riverWMPointerFocusSeats = S.insert seat riverWMPointerFocusSeats}
    _ ->
      ([], state)

removeRiverWMWindow :: RiverWMWindowId -> RiverWMState l -> RiverWMState l
removeRiverWMWindow windowId state@RiverWMState {riverWMWindows} =
  case M.lookup windowId riverWMWindows of
    Nothing -> state
    Just RiverWMWindowState {riverWMWindowXWindow} ->
      state
        { riverWMStackSet = W.delete riverWMWindowXWindow (riverWMStackSet state),
          riverWMWindows = M.delete windowId riverWMWindows,
          riverWMWindowIds = M.delete riverWMWindowXWindow (riverWMWindowIds state),
          riverWMRenderList = L.delete windowId (riverWMRenderList state)
        }

updateOutput ::
  RiverWMOutputId ->
  (RiverWMOutputState -> RiverWMOutputState) ->
  RiverWMState l ->
  RiverWMState l
updateOutput output f state@RiverWMState {riverWMOutputs} =
  state {riverWMOutputs = M.insert output (f $ riverWMOutputState output state) riverWMOutputs}

riverWMOutputState :: RiverWMOutputId -> RiverWMState l -> RiverWMOutputState
riverWMOutputState output RiverWMState {riverWMOutputs} =
  M.findWithDefault defaultRiverWMOutputState output riverWMOutputs

defaultRiverWMOutputState :: RiverWMOutputState
defaultRiverWMOutputState =
  RiverWMOutputState
    { riverWMOutputPosition = Nothing,
      riverWMOutputDimensions = Nothing
    }

updateWindow ::
  RiverWMWindowId ->
  (RiverWMWindowState -> RiverWMWindowState) ->
  RiverWMState l ->
  RiverWMState l
updateWindow windowId f state@RiverWMState {riverWMWindows} =
  state {riverWMWindows = M.adjust f windowId riverWMWindows}

rebuildRiverWMScreens ::
  (LayoutClass l Window, Read (l Window)) =>
  RiverWMState l ->
  RiverWMState l
rebuildRiverWMScreens state@RiverWMState {riverWMStackSet} =
  state {riverWMStackSet = rebuildStackSet state riverWMStackSet}

usableOutputs :: RiverWMState l -> [(RiverWMOutputId, ScreenDetail)]
usableOutputs RiverWMState {riverWMOutputs} =
  [ (output, SD $ Rectangle x y width height)
  | (output, RiverWMOutputState {riverWMOutputPosition, riverWMOutputDimensions}) <- M.toAscList riverWMOutputs,
    Just (width, height) <- [riverWMOutputDimensions],
    let (x, y) = maybe (0, 0) id riverWMOutputPosition
  ]

rebuildStackSet ::
  (LayoutClass l Window, Read (l Window)) =>
  RiverWMState l ->
  W.StackSet WorkspaceId (l Window) Window RiverWMOutputId ScreenDetail ->
  W.StackSet WorkspaceId (l Window) Window RiverWMOutputId ScreenDetail
rebuildStackSet state stackSet =
  stackSet
    { W.current = currentScreen,
      W.visible = visibleScreens,
      W.hidden = hiddenWorkspaces
    }
  where
    screens = nonEmptyUsableOutputs state
    workspaceByTag = M.fromList [(W.tag workspace, workspace) | workspace <- W.workspaces stackSet]
    configuredTags = riverWMConfiguredWorkspaces state
    currentTag = W.currentTag stackSet
    assignedTags = take (length screens) $ currentTag : filter (/= currentTag) configuredTags
    hiddenTags = filter (`notElem` assignedTags) configuredTags
    screenWorkspaces = map workspaceFor assignedTags
    (currentScreen, visibleScreens) =
      case [ W.Screen workspace output detail
           | (workspace, (output, detail)) <- zip screenWorkspaces screens
           ] of
        [] -> error "xmonad river: rebuildStackSet produced no screens"
        screen : rest -> (screen, rest)
    hiddenWorkspaces = map workspaceFor hiddenTags

    workspaceFor tag =
      M.findWithDefault (W.Workspace tag (riverWMLayoutHook $ riverWMConfig state) Nothing) tag workspaceByTag

nonEmptyUsableOutputs :: RiverWMState l -> [(RiverWMOutputId, ScreenDetail)]
nonEmptyUsableOutputs state =
  case usableOutputs state of
    [] -> [(RiverWMOutputId 0, SD $ Rectangle 0 0 1 1)]
    xs -> xs

riverWMConfiguredWorkspaces :: RiverWMState l -> [WorkspaceId]
riverWMConfiguredWorkspaces RiverWMState {riverWMConfig} =
  case riverWMWorkspaces riverWMConfig of
    [] -> ["1"]
    tags -> L.nub tags

initialStackSet ::
  (LayoutClass l Window, Read (l Window)) =>
  RiverWMConfig l ->
  W.StackSet WorkspaceId (l Window) Window RiverWMOutputId ScreenDetail
initialStackSet config =
  W.StackSet
    { W.current = W.Screen (workspaceFor firstWorkspace) (RiverWMOutputId 0) (SD $ Rectangle 0 0 1 1),
      W.visible = [],
      W.hidden = map workspaceFor otherWorkspaces,
      W.floating = M.empty
    }
  where
    workspaces = case L.nub (riverWMWorkspaces config) of
      [] -> ["1"]
      xs -> xs
    (firstWorkspace, otherWorkspaces) =
      case workspaces of
        [] -> error "xmonad river: initialStackSet produced no workspaces"
        workspace : rest -> (workspace, rest)
    workspaceFor tag = W.Workspace tag (riverWMLayoutHook config) Nothing

replaceWorkspaceLayout ::
  WorkspaceId ->
  l Window ->
  W.StackSet WorkspaceId (l Window) Window sid ScreenDetail ->
  W.StackSet WorkspaceId (l Window) Window sid ScreenDetail
replaceWorkspaceLayout workspaceTag layout =
  mapStackSetWorkspace $ \workspace ->
    if W.tag workspace == workspaceTag
      then workspace {W.layout = layout}
      else workspace

mapStackSetWorkspace ::
  (W.Workspace WorkspaceId l Window -> W.Workspace WorkspaceId l Window) ->
  W.StackSet WorkspaceId l Window sid ScreenDetail ->
  W.StackSet WorkspaceId l Window sid ScreenDetail
mapStackSetWorkspace f stackSet =
  stackSet
    { W.current = mapScreen (W.current stackSet),
      W.visible = map mapScreen (W.visible stackSet),
      W.hidden = map f (W.hidden stackSet)
    }
  where
    mapScreen screen = screen {W.workspace = f (W.workspace screen)}

toCoreWindowSet ::
  (LayoutClass l Window, Read (l Window)) =>
  W.StackSet WorkspaceId (l Window) Window RiverWMOutputId ScreenDetail ->
  WindowSet
toCoreWindowSet stackSet =
  W.StackSet
    { W.current = convertScreen 0 (W.current stackSet),
      W.visible = zipWith convertScreen [1 ..] (W.visible stackSet),
      W.hidden = map convertWorkspace (W.hidden stackSet),
      W.floating = W.floating stackSet
    }
  where
    convertScreen index screen =
      W.Screen (convertWorkspace $ W.workspace screen) (S index) (W.screenDetail screen)

    convertWorkspace workspace =
      W.Workspace
        { W.tag = W.tag workspace,
          W.layout = Layout (W.layout workspace),
          W.stack = W.stack workspace
        }

xWindowToRiverWMWindowId :: RiverWMState l -> Window -> RiverWMWindowId
xWindowToRiverWMWindowId RiverWMState {riverWMWindowIds} window =
  case M.lookup window riverWMWindowIds of
    Just windowId -> windowId
    Nothing -> error $ "xmonad river: unknown synthetic window " <> show window

syntheticXWindow :: RiverWMWindowId -> Window
syntheticXWindow (RiverWMWindowId windowId) =
  fromIntegral windowId + 1

tiledEdges :: Rectangle -> [Rectangle] -> RiverWMEdges
tiledEdges rect rects =
  foldr
    combineEdges
    riverWMNoEdges
    [ edge
    | other <- rects,
      other /= rect,
      edge <- adjacentEdges rect other
    ]

adjacentEdges :: Rectangle -> Rectangle -> [RiverWMEdges]
adjacentEdges rect other =
  concat
    [ [riverWMEdgeLeft | rectLeft rect == rectRight other && yOverlaps rect other],
      [riverWMEdgeRight | rectRight rect == rectLeft other && yOverlaps rect other],
      [riverWMEdgeTop | rectTop rect == rectBottom other && xOverlaps rect other],
      [riverWMEdgeBottom | rectBottom rect == rectTop other && xOverlaps rect other]
    ]

combineEdges :: RiverWMEdges -> RiverWMEdges -> RiverWMEdges
combineEdges (RiverWMEdges a) (RiverWMEdges b) = RiverWMEdges (a .|. b)

xOverlaps :: Rectangle -> Rectangle -> Bool
xOverlaps a b = rangesOverlap (rectLeft a) (rectRight a) (rectLeft b) (rectRight b)

yOverlaps :: Rectangle -> Rectangle -> Bool
yOverlaps a b = rangesOverlap (rectTop a) (rectBottom a) (rectTop b) (rectBottom b)

rangesOverlap :: Integer -> Integer -> Integer -> Integer -> Bool
rangesOverlap a1 a2 b1 b2 =
  max a1 b1 < min a2 b2

rectLeft, rectRight, rectTop, rectBottom :: Rectangle -> Integer
rectLeft (Rectangle x _ _ _) = fromIntegral x
rectRight (Rectangle x _ width _) = fromIntegral x + fromIntegral width
rectTop (Rectangle _ y _ _) = fromIntegral y
rectBottom (Rectangle _ y _ height) = fromIntegral y + fromIntegral height

rectCenterPosition :: Rectangle -> (Position, Position)
rectCenterPosition (Rectangle x y width height) =
  (x + fromIntegral (width `div` 2), y + fromIntegral (height `div` 2))

scaleRationalRect :: Rectangle -> W.RationalRect -> Rectangle
scaleRationalRect (Rectangle sx sy sw sh) (W.RationalRect rx ry rw rh) =
  Rectangle
    (sx + scale sw rx)
    (sy + scale sh ry)
    (scale sw rw)
    (scale sh rh)
  where
    scale size ratio = floor (toRational size * ratio)

restoreRiverWMWindowWorkspace ::
  RiverWMWindowId ->
  String ->
  RiverWMState l ->
  IO (RiverWMState l)
restoreRiverWMWindowWorkspace windowId identifier state@RiverWMState {riverWMStackSet, riverWMWindows, riverWMConfig} = do
  stored <- readPersistedRiverWMWorkspaces
  pure $
    case (M.lookup identifier stored, M.lookup windowId riverWMWindows) of
      (Just workspace, Just RiverWMWindowState {riverWMWindowXWindow})
        | workspace `elem` riverWMWorkspaces riverWMConfig ->
            state {riverWMStackSet = W.shiftWin workspace riverWMWindowXWindow riverWMStackSet}
      _ -> state

persistRiverWMState :: RiverWMState l -> IO ()
persistRiverWMState state = do
  old <- readPersistedRiverWMWorkspaces
  path <- persistedRiverWMWorkspacesPath
  let current = currentRiverWMWorkspaceMap state
      merged = current `M.union` old
  writeFile path $
    unlines
      [ sanitizeField identifier ++ "\t" ++ sanitizeField workspace
      | (identifier, workspace) <- M.toAscList merged
      ]
  persistRiverWMStatus state

persistRiverWMStatus :: RiverWMState l -> IO ()
persistRiverWMStatus state = do
  path <- persistedRiverWMStatusPath
  let tmpPath = path ++ ".tmp"
  writeFile tmpPath (formatRiverWMStatus state)
  renameFile tmpPath path

formatRiverWMStatus :: RiverWMState l -> String
formatRiverWMStatus state@RiverWMState {riverWMStackSet} =
  unlines $
    map (formatWorkspace state) (W.workspaces riverWMStackSet)
      ++ concatMap (formatWorkspaceWindows state) (W.workspaces riverWMStackSet)

formatWorkspace :: RiverWMState l -> W.Workspace WorkspaceId layout Window -> String
formatWorkspace RiverWMState {riverWMStackSet} workspace =
  line
    [ "workspace",
      W.tag workspace,
      workspaceState,
      showBool (isSpecialRiverWMWorkspace $ W.tag workspace)
    ]
  where
    tag = W.tag workspace
    visibleTags = map (W.tag . W.workspace) (W.visible riverWMStackSet)
    workspaceState
      | tag == W.currentTag riverWMStackSet = "active"
      | tag `elem` visibleTags = "visible"
      | null (W.integrate' $ W.stack workspace) = "empty"
      | otherwise = "hidden"

formatWorkspaceWindows :: RiverWMState l -> W.Workspace WorkspaceId layout Window -> [String]
formatWorkspaceWindows RiverWMState {riverWMStackSet, riverWMWindowIds, riverWMWindows} workspace =
  [ line
      [ "window",
        W.tag workspace,
        show windowId,
        maybe "" id (riverWMWindowTitle windowState),
        maybe "" id (riverWMWindowAppId windowState),
        showBool (Just window == W.peek riverWMStackSet),
        showBool (isMinimizedRiverWMWorkspace $ W.tag workspace),
        maybe "" show rectX,
        maybe "" show rectY
      ]
  | window <- W.integrate' (W.stack workspace),
    Just windowId <- [M.lookup window riverWMWindowIds],
    Just windowState <- [M.lookup windowId riverWMWindows],
    let (rectX, rectY) = riverWMWindowPosition windowState
  ]
  where
    riverWMWindowPosition RiverWMWindowState {riverWMWindowDesired = Just (Rectangle x y _ _)} =
      (Just x, Just y)
    riverWMWindowPosition _ =
      (Nothing, Nothing)

isSpecialRiverWMWorkspace :: WorkspaceId -> Bool
isSpecialRiverWMWorkspace workspace =
  isMinimizedRiverWMWorkspace workspace || "__scratchpad:" `L.isPrefixOf` workspace

isMinimizedRiverWMWorkspace :: WorkspaceId -> Bool
isMinimizedRiverWMWorkspace = (== "__minimized")

line :: [String] -> String
line = L.intercalate "\t" . map sanitizeField

showBool :: Bool -> String
showBool True = "true"
showBool False = "false"

currentRiverWMWorkspaceMap :: RiverWMState l -> M.Map String WorkspaceId
currentRiverWMWorkspaceMap RiverWMState {riverWMStackSet, riverWMWindowIds, riverWMWindows} =
  M.fromList
    [ (identifier, W.tag workspace)
    | workspace <- W.workspaces riverWMStackSet,
      window <- W.integrate' (W.stack workspace),
      Just windowId <- [M.lookup window riverWMWindowIds],
      Just RiverWMWindowState {riverWMWindowIdentifier = Just identifier} <- [M.lookup windowId riverWMWindows]
    ]

readPersistedRiverWMWorkspaces :: IO (M.Map String WorkspaceId)
readPersistedRiverWMWorkspaces = do
  path <- persistedRiverWMWorkspacesPath
  content <- readFileIfExists path
  pure $ M.fromList $ mapMaybe parseLine (lines content)
  where
    parseLine row =
      case break (== '\t') row of
        (identifier, '\t' : workspace)
          | not (null identifier) && not (null workspace) -> Just (identifier, workspace)
        _ -> Nothing

persistedRiverWMWorkspacesPath :: IO FilePath
persistedRiverWMWorkspacesPath = do
  riverWMStatePath "window-workspaces.tsv"

persistedRiverWMStatusPath :: IO FilePath
persistedRiverWMStatusPath =
  riverWMStatePath "status.tsv"

riverWMStatePath :: FilePath -> IO FilePath
riverWMStatePath filename = do
  stateHome <- lookupEnv "XDG_STATE_HOME"
  home <- lookupEnv "HOME"
  let base =
        case (stateHome, home) of
          (Just value, _) -> value
          (Nothing, Just value) -> value </> ".local" </> "state"
          (Nothing, Nothing) -> "."
      dir = base </> "river-xmonad"
  createDirectoryIfMissing True dir
  pure $ dir </> filename

readFileIfExists :: FilePath -> IO String
readFileIfExists path =
  withFile path ReadMode $ \handle ->
    do
      content <- hGetContents handle
      length content `seq` pure content
      `catch` \(_ :: IOException) -> pure ""

sanitizeField :: String -> String
sanitizeField =
  filter (\char -> char /= '\t' && char /= '\n' && char /= '\r')

emptyRiverWMXState ::
  (LayoutClass l Window, Read (l Window)) =>
  Directories ->
  l Window ->
  XState
emptyRiverWMXState _dirs layout =
  XState
    { windowset = toCoreWindowSet $ initialStackSet (defaultRiverWMConfig layout),
      mapped = S.empty,
      waitingUnmap = M.empty,
      dragging = Nothing,
      numberlockMask = 0,
      extensibleState = M.empty
    }

riverWMXConf ::
  (LayoutClass l Window, Read (l Window)) =>
  Directories ->
  l Window ->
  XConf
riverWMXConf dirs layout =
  XConf
    { display = Display nullPtr,
      config = syntheticRiverWMXConfig layout,
      theRoot = 0,
      normalBorder = 0,
      focusedBorder = 0,
      keyActions = M.empty,
      buttonActions = M.empty,
      mouseFocused = False,
      mousePosition = Nothing,
      currentEvent = Nothing,
      directories = dirs
    }

syntheticRiverWMXConfig ::
  (LayoutClass l Window, Read (l Window)) =>
  l Window ->
  XConfig Layout
syntheticRiverWMXConfig layout =
  XConfig
    { normalBorderColor = "black",
      focusedBorderColor = "white",
      terminal = "",
      layoutHook = Layout layout,
      manageHook = mempty,
      handleEventHook = \_ -> pure mempty,
      workspaces = ["1"],
      modMask = 0,
      keys = const M.empty,
      mouseBindings = const M.empty,
      borderWidth = 0,
      logHook = pure (),
      startupHook = pure (),
      focusFollowsMouse = False,
      clickJustFocuses = False,
      clientMask = 0,
      rootMask = 0,
      handleExtraArgs = \_ conf -> pure conf,
      extensibleConf = M.empty
    }
