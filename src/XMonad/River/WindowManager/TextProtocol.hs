{-# LANGUAGE FlexibleContexts #-}

-----------------------------------------------------------------------------
-- |
-- Module      :  XMonad.River.WindowManager.TextProtocol
-- Copyright   :  (c) The xmonad contributors
-- License     :  BSD3-style (see LICENSE)
--
-- Maintainer  :  xmonad@haskell.org
-- Stability   :  experimental
-- Portability :  not portable
--
-- Line-oriented protocol for a thin @river-window-management-v1@ frontend.
-----------------------------------------------------------------------------

module XMonad.River.WindowManager.TextProtocol
  ( RiverWMTextInput(..)
  , parseRiverWMTextInput
  , formatRiverWMRequest
  , formatRiverWMRequests
  , runRiverWMTextProtocol
  ) where

import XMonad.Core
import XMonad.Layout
import XMonad.River.WindowManager

import Graphics.X11.Xlib (Window)
import qualified XMonad.StackSet as W
import System.IO
import Text.Read (readMaybe)

data RiverWMTextInput
  = RiverWMTextEvent !RiverWMEvent
  | RiverWMTextCommand !String
  deriving (Eq, Show)

parseRiverWMTextInput :: String -> Either String RiverWMTextInput
parseRiverWMTextInput line =
  case words line of
    ["output-created", output] ->
      RiverWMTextEvent . RiverWMOutputCreated <$> parseOutput output
    ["output-removed", output] ->
      RiverWMTextEvent . RiverWMOutputRemoved <$> parseOutput output
    ["output-position", output, x, y] ->
      RiverWMTextEvent <$> (RiverWMOutputPosition <$> parseOutput output <*> parseRead "x" x <*> parseRead "y" y)
    ["output-dimensions", output, width, height] ->
      RiverWMTextEvent <$> (RiverWMOutputDimensions <$> parseOutput output <*> parseRead "width" width <*> parseRead "height" height)
    ["seat-created", seat] ->
      RiverWMTextEvent . RiverWMSeatCreated <$> parseSeat seat
    ["seat-removed", seat] ->
      RiverWMTextEvent . RiverWMSeatRemoved <$> parseSeat seat
    ["window-created", window] ->
      RiverWMTextEvent . RiverWMWindowCreated <$> parseWindow window
    ["window-closed", window] ->
      RiverWMTextEvent . RiverWMWindowClosed <$> parseWindow window
    ["window-dimensions", window, width, height] ->
      RiverWMTextEvent <$> (RiverWMWindowDimensions <$> parseWindow window <*> parseRead "width" width <*> parseRead "height" height)
    ["manage-start"] ->
      Right $ RiverWMTextEvent RiverWMManageStart
    ["render-start"] ->
      Right $ RiverWMTextEvent RiverWMRenderStart
    "command" : command ->
      Right $ RiverWMTextCommand (unwords command)
    [] ->
      Left "empty river wm text input"
    eventName : _ ->
      Left $ "unknown river wm text input: " <> eventName

formatRiverWMRequest :: RiverWMRequest -> String
formatRiverWMRequest request =
  case request of
    RiverWMGetWindowNode window ->
      unwords ["get-window-node", formatWindow window]
    RiverWMProposeDimensions window width height ->
      unwords ["propose-dimensions", formatWindow window, show width, show height]
    RiverWMSetTiled window edges ->
      unwords ["set-tiled", formatWindow window, formatEdges edges]
    RiverWMFocusWindow seat window ->
      unwords ["focus-window", formatSeat seat, formatWindow window]
    RiverWMClearFocus seat ->
      unwords ["clear-focus", formatSeat seat]
    RiverWMPointerWarp seat x y ->
      unwords ["pointer-warp", formatSeat seat, show x, show y]
    RiverWMSetPosition window x y ->
      unwords ["set-position", formatWindow window, show x, show y]
    RiverWMSetBorders window edges width (RiverWMColor red green blue alpha) ->
      unwords ["set-borders", formatWindow window, formatEdges edges, show width, show red, show green, show blue, show alpha]
    RiverWMShowWindow window ->
      unwords ["show-window", formatWindow window]
    RiverWMHideWindow window ->
      unwords ["hide-window", formatWindow window]
    RiverWMPlaceWindowTop window ->
      unwords ["place-window-top", formatWindow window]
    RiverWMManageDirty ->
      "manage-dirty"
    RiverWMManageFinish ->
      "manage-finish"
    RiverWMRenderFinish ->
      "render-finish"

formatRiverWMRequests :: [RiverWMRequest] -> String
formatRiverWMRequests requests =
  unlines $ map formatRiverWMRequest requests ++ ["done"]

runRiverWMTextProtocol
  :: (LayoutClass l Window, Read (l Window))
  => RiverWMState l
  -> IO ()
runRiverWMTextProtocol = go
  where
    go state = do
      eof <- hIsEOF stdin
      if eof
        then pure ()
        else do
          line <- getLine
          state' <- case parseRiverWMTextInput line of
            Left err -> do
              hPutStrLn stderr err
              putStr $ formatRiverWMRequests []
              hFlush stdout
              pure state
            Right input -> do
              (requests, nextState) <- handleRiverWMTextInput input state
              putStr $ formatRiverWMRequests requests
              hFlush stdout
              pure nextState
          go state'

handleRiverWMTextInput
  :: (LayoutClass l Window, Read (l Window))
  => RiverWMTextInput
  -> RiverWMState l
  -> IO ([RiverWMRequest], RiverWMState l)
handleRiverWMTextInput input state =
  case input of
    RiverWMTextEvent event ->
      handleRiverWMEvent event state
    RiverWMTextCommand command ->
      handleRiverWMCommand command state

handleRiverWMCommand
  :: (LayoutClass l Window, Read (l Window))
  => String
  -> RiverWMState l
  -> IO ([RiverWMRequest], RiverWMState l)
handleRiverWMCommand raw state =
  case words raw of
    ["shrink"] ->
      handleRiverWMLayoutMessage Shrink state
    ["expand"] ->
      handleRiverWMLayoutMessage Expand state
    ["next-layout"] ->
      handleRiverWMLayoutMessage NextLayout state
    ["first-layout"] ->
      handleRiverWMLayoutMessage FirstLayout state
    ["inc-master", n] ->
      case readMaybe n of
        Just n' -> handleRiverWMLayoutMessage (IncMasterN n') state
        Nothing -> unknown
    ["dec-master"] ->
      handleRiverWMLayoutMessage (IncMasterN (-1)) state
    "jump-layout" : layoutName ->
      handleRiverWMLayoutMessage (JumpToLayout $ unwords layoutName) state
    ["focus-up"] ->
      pure $ modifyRiverWMStackSet W.focusUp state
    ["focus-down"] ->
      pure $ modifyRiverWMStackSet W.focusDown state
    ["focus-master"] ->
      pure $ modifyRiverWMStackSet W.focusMaster state
    ["swap-up"] ->
      pure $ modifyRiverWMStackSet W.swapUp state
    ["swap-down"] ->
      pure $ modifyRiverWMStackSet W.swapDown state
    ["swap-master"] ->
      pure $ modifyRiverWMStackSet W.swapMaster state
    ["refresh"] ->
      pure ([RiverWMManageDirty], state)
    _ ->
      unknown
  where
    unknown = do
      hPutStrLn stderr $ "unknown river wm command: " <> raw
      pure ([], state)

parseWindow :: String -> Either String RiverWMWindowId
parseWindow raw = RiverWMWindowId <$> parseRead "window" raw

parseOutput :: String -> Either String RiverWMOutputId
parseOutput raw = RiverWMOutputId <$> parseRead "output" raw

parseSeat :: String -> Either String RiverWMSeatId
parseSeat raw = RiverWMSeatId <$> parseRead "seat" raw

parseRead :: Read a => String -> String -> Either String a
parseRead label raw =
  case readMaybe raw of
    Just value -> Right value
    Nothing    -> Left $ "invalid " <> label <> ": " <> raw

formatWindow :: RiverWMWindowId -> String
formatWindow (RiverWMWindowId window) = show window

formatSeat :: RiverWMSeatId -> String
formatSeat (RiverWMSeatId seat) = show seat

formatEdges :: RiverWMEdges -> String
formatEdges (RiverWMEdges edges) = show edges
