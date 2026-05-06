module Main where

import XMonad.Layout
import XMonad.River.WindowManager
import XMonad.River.WindowManager.TextProtocol

main :: IO ()
main = do
  let tall = Tall 1 (3 / 100) (1 / 2)
      layout = tall ||| Mirror tall ||| Full
  initialRiverWMState (defaultRiverWMConfig layout) >>= runRiverWMTextProtocol
