module Test.Main where

import Prelude

import Effect (Effect)
import Main as AppMain

main :: Effect Unit
main = AppMain.runSelfTest
