module Test.Main (main) where

import Prelude

import Csv.Suite (runFullSuite)
import Data.Array as Array
import Effect (Effect)
import Effect.Console (log)
import Node.Process as Process
import Partial.Unsafe (unsafePartial)

main :: Effect Unit
main = do
  let res = runFullSuite
  if res.failed > 0 then do
    let
      printFails i =
        if i >= Array.length res.failures then pure unit
        else do
          log ("FAIL: " <> unsafePartial (Array.unsafeIndex res.failures i))
          printFails (i + 1)
    printFails 0
    log ("TEST SUITE FAILED: " <> show res.passed <> "/" <> show res.total <> " passed, " <> show res.failed <> " failed")
    Process.exit' 1
  else
    log ("TEST SUITE PASSED: " <> show res.passed <> "/" <> show res.total <> " cases (digest=" <> res.digest <> ")")
