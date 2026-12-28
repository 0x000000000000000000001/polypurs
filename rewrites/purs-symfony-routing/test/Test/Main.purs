module Test.Main where

import Prelude

import Data.Foldable (for_)
import Effect (Effect)
import Effect.Console as Console
import Node.Process as Process
import Symfony.Routing.TestSuite (runAllTests)

main :: Effect Unit
main = do
  let rep = runAllTests
  for_ rep.failures \f ->
    Console.log ("FAIL " <> f.name <> ": " <> f.detail)
  Console.log
    ( "TEST_SUITE passed=" <> show rep.passed
        <> "/" <> show rep.total
        <> " failed=" <> show rep.failed
        <> " digest=" <> show rep.digest
    )
  when (rep.failed > 0) (Process.exit' 1)
