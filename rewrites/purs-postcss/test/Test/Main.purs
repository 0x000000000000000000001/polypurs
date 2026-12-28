module Test.Main where

import Prelude

import Effect (Effect)
import PostCSS.SelfTest (runSelftest)

main :: Effect Unit
main = runSelftest
