module Main where

import Prelude

import Data.Array as Array
import Data.Either (Either(..))
import Data.Foldable (for_)
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Effect (Effect)
import Effect.Console as Console
import Node.Process as Process
import Symfony.Routing (routerStats)
import Symfony.Routing.Fixtures (buildLargeSuite, runBenchWorkload)
import Symfony.Routing.TestSuite (runAllTests)

-- | Normalize CLI arguments across runtimes where Node.Process.argv has either
-- | a 2-slot prefix ([runtime, script, ...]: node, purust, pypurs) or a
-- | 1-slot prefix ([binary, ...]: gopurs, phpurs).
extractCmdArgs :: Array String -> Array String
extractCmdArgs argv = go 1
  where
  len = Array.length argv
  isCmd s =
    s == "selftest"
      || s == "parity"
      || s == "stats"
      || s == "bench"
  go i
    | i >= len = []
    | otherwise = case Array.index argv i of
        Just s ->
          if isCmd s then Array.slice i len argv
          else go (i + 1)
        Nothing -> []

main :: Effect Unit
main = do
  argv <- Process.argv
  let args = extractCmdArgs argv
  case Array.index args 0 of
    Nothing -> runSelfTest
    Just "selftest" -> runSelfTest
    Just "parity" -> runParity
    Just "stats" -> runStats
    Just "bench" ->
      let iters = fromMaybe 100 (Array.index args 1 >>= Int.fromString)
      in runBench iters
    Just cmd -> do
      Console.log ("Unknown command: " <> cmd)
      Process.exit' 2

runSelfTest :: Effect Unit
runSelfTest = do
  let rep = runAllTests
  for_ rep.failures \f ->
    Console.log ("FAIL " <> f.name <> ": " <> f.detail)
  Console.log
    ( "SELFTEST passed=" <> show rep.passed
        <> "/" <> show rep.total
        <> " failed=" <> show rep.failed
        <> " digest=" <> show rep.digest
    )
  when (rep.failed > 0) (Process.exit' 1)

runParity :: Effect Unit
runParity = do
  let rep = runAllTests
  for_ rep.traceLines Console.log
  Console.log
    ( "SUMMARY passed=" <> show rep.passed
        <> "/" <> show rep.total
        <> " failed=" <> show rep.failed
        <> " digest=" <> show rep.digest
    )
  when (rep.failed > 0) (Process.exit' 1)

runStats :: Effect Unit
runStats =
  case buildLargeSuite of
    Left err -> do
      Console.log ("ERROR: " <> err)
      Process.exit' 1
    Right suite -> do
      let st = routerStats suite.router
      Console.log ("total_routes=" <> show st.totalRoutes)
      Console.log ("static_routes=" <> show st.staticRouteCount <> " static_paths=" <> show st.staticBucketCount)
      Console.log ("dynamic_routes=" <> show st.dynamicRouteCount)
      Console.log ("radix_nodes=" <> show st.radixStats.nodeCount <> " radix_leaves=" <> show st.radixStats.leafCount <> " radix_max_depth=" <> show st.radixStats.maxDepth)
      Console.log ("fast_matchers=" <> show st.fastMatcherCount <> " general_regex=" <> show st.generalRegexCount)

runBench :: Int -> Effect Unit
runBench iters =
  case runBenchWorkload iters of
    Left err -> do
      Console.log ("BENCH_ERROR: " <> err)
      Process.exit' 1
    Right checksum ->
      Console.log ("BENCH iters=" <> show iters <> " checksum=" <> show checksum)
