module Properties.River.WindowManager.TextProtocol where

import Test.QuickCheck

import XMonad.River.WindowManager
import XMonad.River.WindowManager.TextProtocol

prop_wm_text_parse_window_created :: Property
prop_wm_text_parse_window_created =
  parseRiverWMTextInput "window-created 42" ===
    Right (RiverWMTextEvent $ RiverWMWindowCreated (RiverWMWindowId 42))

prop_wm_text_parse_command_preserves_words :: Property
prop_wm_text_parse_command_preserves_words =
  parseRiverWMTextInput "command jump-layout Mirror Tall" ===
    Right (RiverWMTextCommand "jump-layout Mirror Tall")

prop_wm_text_format_request_batch :: Property
prop_wm_text_format_request_batch =
  formatRiverWMRequests
    [ RiverWMProposeDimensions (RiverWMWindowId 2) 50 60
    , RiverWMSetPosition (RiverWMWindowId 2) 10 20
    , RiverWMManageFinish
    ] ===
      unlines
        [ "propose-dimensions 2 50 60"
        , "set-position 2 10 20"
        , "manage-finish"
        , "done"
        ]
