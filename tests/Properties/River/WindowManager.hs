{-# LANGUAGE FlexibleContexts #-}

module Properties.River.WindowManager where

import Test.QuickCheck

import Graphics.X11.Xlib (Window)
import XMonad.Core (Directories, Directories'(..), LayoutClass)
import XMonad.Layout
import XMonad.River.WindowManager
import qualified XMonad.StackSet as W

testDirectories :: Directories
testDirectories = Directories
  { dataDir = "."
  , cfgDir = "."
  , cacheDir = "."
  }

initialTallState :: RiverWMState Tall
initialTallState =
  initialRiverWMStateWithDirectories testDirectories $
    defaultRiverWMConfig (Tall 1 (3 / 100) (1 / 2))

initialFullState :: RiverWMState Full
initialFullState =
  initialRiverWMStateWithDirectories testDirectories $
    defaultRiverWMConfig Full

initialClickToFocusTallState :: RiverWMState Tall
initialClickToFocusTallState =
  initialRiverWMStateWithDirectories testDirectories $
    (defaultRiverWMConfig (Tall 1 (3 / 100) (1 / 2)))
      { riverWMFocusFollowsPointer = False
      }

initialMouseFollowsFocusTallState :: RiverWMState Tall
initialMouseFollowsFocusTallState =
  initialRiverWMStateWithDirectories testDirectories $
    (defaultRiverWMConfig (Tall 1 (3 / 100) (1 / 2)))
      { riverWMMouseFollowsFocus = True
      }

applyEvents
  :: (LayoutClass l Window, Read (l Window))
  => [RiverWMEvent]
  -> RiverWMState l
  -> IO ([RiverWMRequest], RiverWMState l)
applyEvents events state0 =
  foldl step (pure ([], state0)) events
  where
    step action event = do
      (requests, state) <- action
      (requests', state') <- handleRiverWMEvent event state
      pure (requests ++ requests', state')

prop_river_wm_tall_manage_proposes_stable_windows :: Property
prop_river_wm_tall_manage_proposes_stable_windows = ioProperty $ do
  (requests, _) <- applyEvents
    [ RiverWMOutputCreated (RiverWMOutputId 7)
    , RiverWMOutputPosition (RiverWMOutputId 7) 10 20
    , RiverWMOutputDimensions (RiverWMOutputId 7) 100 60
    , RiverWMSeatCreated (RiverWMSeatId 1)
    , RiverWMWindowCreated (RiverWMWindowId 1)
    , RiverWMWindowCreated (RiverWMWindowId 2)
    , RiverWMManageStart
    ]
    initialTallState

  pure $
    counterexample (show requests) $
      requests ===
        [ RiverWMGetWindowNode (RiverWMWindowId 1)
        , RiverWMGetWindowNode (RiverWMWindowId 2)
        , RiverWMProposeDimensions (RiverWMWindowId 2) 50 60
        , RiverWMSetTiled (RiverWMWindowId 2) riverWMEdgeRight
        , RiverWMProposeDimensions (RiverWMWindowId 1) 50 60
        , RiverWMSetTiled (RiverWMWindowId 1) riverWMEdgeLeft
        , RiverWMFocusWindow (RiverWMSeatId 1) (RiverWMWindowId 2)
        , RiverWMManageFinish
        ]

prop_river_wm_shrink_requests_manage_dirty :: Property
prop_river_wm_shrink_requests_manage_dirty = ioProperty $ do
  (_, state1) <- applyEvents
    [ RiverWMOutputCreated (RiverWMOutputId 7)
    , RiverWMOutputDimensions (RiverWMOutputId 7) 100 60
    , RiverWMWindowCreated (RiverWMWindowId 1)
    , RiverWMWindowCreated (RiverWMWindowId 2)
    , RiverWMManageStart
    ]
    initialTallState

  (dirtyRequests, state2) <- handleRiverWMLayoutMessage Shrink state1
  (manageRequests, _) <- handleRiverWMEvent RiverWMManageStart state2

  pure $
    counterexample (show (dirtyRequests, manageRequests)) $
      (dirtyRequests, manageRequests) ===
        ( [RiverWMManageDirty]
        , [ RiverWMProposeDimensions (RiverWMWindowId 2) 47 60
          , RiverWMSetTiled (RiverWMWindowId 2) riverWMEdgeRight
          , RiverWMProposeDimensions (RiverWMWindowId 1) 53 60
          , RiverWMSetTiled (RiverWMWindowId 1) riverWMEdgeLeft
          , RiverWMManageFinish
          ]
        )

prop_river_wm_full_hides_non_layout_windows :: Property
prop_river_wm_full_hides_non_layout_windows = ioProperty $ do
  (_, state1) <- applyEvents
    [ RiverWMOutputCreated (RiverWMOutputId 7)
    , RiverWMOutputDimensions (RiverWMOutputId 7) 100 60
    , RiverWMWindowCreated (RiverWMWindowId 1)
    , RiverWMWindowCreated (RiverWMWindowId 2)
    , RiverWMManageStart
    , RiverWMWindowDimensions (RiverWMWindowId 1) 100 60
    , RiverWMWindowDimensions (RiverWMWindowId 2) 100 60
    ]
    initialFullState

  (renderRequests, _) <- handleRiverWMEvent RiverWMRenderStart state1

  pure $
    counterexample (show renderRequests) $
      renderRequests ===
        [ RiverWMHideWindow (RiverWMWindowId 1)
        , RiverWMSetBorders (RiverWMWindowId 2) riverWMAllEdges 0 (RiverWMColor maxBound maxBound maxBound maxBound)
        , RiverWMSetPosition (RiverWMWindowId 2) 0 0
        , RiverWMShowWindow (RiverWMWindowId 2)
        , RiverWMPlaceWindowTop (RiverWMWindowId 2)
        , RiverWMRenderFinish
        ]

prop_river_wm_tall_render_uses_output_position :: Property
prop_river_wm_tall_render_uses_output_position = ioProperty $ do
  (_, state1) <- applyEvents
    [ RiverWMOutputCreated (RiverWMOutputId 7)
    , RiverWMOutputPosition (RiverWMOutputId 7) 10 20
    , RiverWMOutputDimensions (RiverWMOutputId 7) 100 60
    , RiverWMWindowCreated (RiverWMWindowId 1)
    , RiverWMWindowCreated (RiverWMWindowId 2)
    , RiverWMManageStart
    , RiverWMWindowDimensions (RiverWMWindowId 1) 50 60
    , RiverWMWindowDimensions (RiverWMWindowId 2) 50 60
    ]
    initialTallState

  (renderRequests, _) <- handleRiverWMEvent RiverWMRenderStart state1

  pure $
    counterexample (show renderRequests) $
      renderRequests ===
        [ RiverWMSetBorders (RiverWMWindowId 1) riverWMAllEdges 0 (RiverWMColor 0 0 0 maxBound)
        , RiverWMSetPosition (RiverWMWindowId 1) 60 20
        , RiverWMShowWindow (RiverWMWindowId 1)
        , RiverWMSetBorders (RiverWMWindowId 2) riverWMAllEdges 0 (RiverWMColor maxBound maxBound maxBound maxBound)
        , RiverWMSetPosition (RiverWMWindowId 2) 10 20
        , RiverWMShowWindow (RiverWMWindowId 2)
        , RiverWMPlaceWindowTop (RiverWMWindowId 1)
        , RiverWMPlaceWindowTop (RiverWMWindowId 2)
        , RiverWMRenderFinish
        ]

prop_river_wm_stackset_updates_request_manage :: Property
prop_river_wm_stackset_updates_request_manage = ioProperty $ do
  (_, state1) <- applyEvents
    [ RiverWMOutputCreated (RiverWMOutputId 7)
    , RiverWMOutputDimensions (RiverWMOutputId 7) 100 60
    , RiverWMSeatCreated (RiverWMSeatId 1)
    , RiverWMWindowCreated (RiverWMWindowId 1)
    , RiverWMWindowCreated (RiverWMWindowId 2)
    , RiverWMManageStart
    ]
    initialTallState

  let (dirtyRequests, state2) = modifyRiverWMStackSet W.focusDown state1
  (manageRequests, _) <- handleRiverWMEvent RiverWMManageStart state2

  pure $
    counterexample (show (dirtyRequests, manageRequests)) $
      (dirtyRequests, manageRequests) ===
        ( [RiverWMManageDirty]
        , [ RiverWMProposeDimensions (RiverWMWindowId 2) 50 60
          , RiverWMSetTiled (RiverWMWindowId 2) riverWMEdgeRight
          , RiverWMProposeDimensions (RiverWMWindowId 1) 50 60
          , RiverWMSetTiled (RiverWMWindowId 1) riverWMEdgeLeft
          , RiverWMFocusWindow (RiverWMSeatId 1) (RiverWMWindowId 1)
          , RiverWMManageFinish
          ]
        )

prop_river_wm_pointer_enter_focuses_window :: Property
prop_river_wm_pointer_enter_focuses_window = ioProperty $ do
  (_, state1) <- applyEvents
    [ RiverWMSeatCreated (RiverWMSeatId 1)
    , RiverWMWindowCreated (RiverWMWindowId 1)
    , RiverWMWindowCreated (RiverWMWindowId 2)
    ]
    initialTallState

  (requests, state2) <- handleRiverWMEvent
    (RiverWMPointerEnter (RiverWMSeatId 1) (RiverWMWindowId 1))
    state1

  pure $
    counterexample (show (requests, W.peek $ riverWMStackSet state2)) $
      (requests, W.peek $ riverWMStackSet state2) ===
        ([RiverWMManageDirty], Just 2)

prop_river_wm_pointer_enter_respects_click_to_focus :: Property
prop_river_wm_pointer_enter_respects_click_to_focus = ioProperty $ do
  (_, state1) <- applyEvents
    [ RiverWMSeatCreated (RiverWMSeatId 1)
    , RiverWMWindowCreated (RiverWMWindowId 1)
    , RiverWMWindowCreated (RiverWMWindowId 2)
    ]
    initialClickToFocusTallState

  (requests, state2) <- handleRiverWMEvent
    (RiverWMPointerEnter (RiverWMSeatId 1) (RiverWMWindowId 1))
    state1

  pure $
    counterexample (show (requests, W.peek $ riverWMStackSet state2)) $
      (requests, W.peek $ riverWMStackSet state2) ===
        ([], Just 3)

prop_river_wm_mouse_follows_keyboard_focus :: Property
prop_river_wm_mouse_follows_keyboard_focus = ioProperty $ do
  (_, state1) <- applyEvents
    [ RiverWMOutputCreated (RiverWMOutputId 7)
    , RiverWMOutputDimensions (RiverWMOutputId 7) 100 60
    , RiverWMSeatCreated (RiverWMSeatId 1)
    , RiverWMWindowCreated (RiverWMWindowId 1)
    , RiverWMWindowCreated (RiverWMWindowId 2)
    , RiverWMManageStart
    ]
    initialMouseFollowsFocusTallState

  let (_, state2) = modifyRiverWMStackSet W.focusDown state1
  (requests, _) <- handleRiverWMEvent RiverWMManageStart state2

  pure $
    counterexample (show requests) $
      requests ===
        [ RiverWMProposeDimensions (RiverWMWindowId 2) 50 60
        , RiverWMSetTiled (RiverWMWindowId 2) riverWMEdgeRight
        , RiverWMProposeDimensions (RiverWMWindowId 1) 50 60
        , RiverWMSetTiled (RiverWMWindowId 1) riverWMEdgeLeft
        , RiverWMFocusWindow (RiverWMSeatId 1) (RiverWMWindowId 1)
        , RiverWMPointerWarp (RiverWMSeatId 1) 75 30
        , RiverWMManageFinish
        ]

prop_river_wm_forced_mouse_follow_warps_same_focused_window :: Property
prop_river_wm_forced_mouse_follow_warps_same_focused_window = ioProperty $ do
  (_, state1) <- applyEvents
    [ RiverWMOutputCreated (RiverWMOutputId 7)
    , RiverWMOutputDimensions (RiverWMOutputId 7) 100 60
    , RiverWMSeatCreated (RiverWMSeatId 1)
    , RiverWMWindowCreated (RiverWMWindowId 1)
    , RiverWMWindowCreated (RiverWMWindowId 2)
    , RiverWMManageStart
    ]
    initialMouseFollowsFocusTallState

  let (_, state2) = modifyRiverWMStackSetAndWarpPointer id state1
  (requests, _) <- handleRiverWMEvent RiverWMManageStart state2

  pure $
    counterexample (show requests) $
      requests ===
        [ RiverWMProposeDimensions (RiverWMWindowId 2) 50 60
        , RiverWMSetTiled (RiverWMWindowId 2) riverWMEdgeRight
        , RiverWMProposeDimensions (RiverWMWindowId 1) 50 60
        , RiverWMSetTiled (RiverWMWindowId 1) riverWMEdgeLeft
        , RiverWMFocusWindow (RiverWMSeatId 1) (RiverWMWindowId 2)
        , RiverWMPointerWarp (RiverWMSeatId 1) 25 30
        , RiverWMManageFinish
        ]

prop_river_wm_pointer_focus_does_not_warp_pointer :: Property
prop_river_wm_pointer_focus_does_not_warp_pointer = ioProperty $ do
  (_, state1) <- applyEvents
    [ RiverWMOutputCreated (RiverWMOutputId 7)
    , RiverWMOutputDimensions (RiverWMOutputId 7) 100 60
    , RiverWMSeatCreated (RiverWMSeatId 1)
    , RiverWMWindowCreated (RiverWMWindowId 1)
    , RiverWMWindowCreated (RiverWMWindowId 2)
    , RiverWMManageStart
    ]
    initialMouseFollowsFocusTallState

  (_, state2) <- handleRiverWMEvent
    (RiverWMPointerEnter (RiverWMSeatId 1) (RiverWMWindowId 1))
    state1
  (requests, _) <- handleRiverWMEvent RiverWMManageStart state2

  pure $
    counterexample (show requests) $
      requests ===
        [ RiverWMProposeDimensions (RiverWMWindowId 2) 50 60
        , RiverWMSetTiled (RiverWMWindowId 2) riverWMEdgeRight
        , RiverWMProposeDimensions (RiverWMWindowId 1) 50 60
        , RiverWMSetTiled (RiverWMWindowId 1) riverWMEdgeLeft
        , RiverWMFocusWindow (RiverWMSeatId 1) (RiverWMWindowId 1)
        , RiverWMManageFinish
        ]
