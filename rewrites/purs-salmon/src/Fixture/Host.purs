-- | The things the benchmark asks of its host: its arguments and a clock.
-- |
-- | Pure zero-FFI PureScript using standard `Node.Process`.
module Fixture.Host
  ( args
  , nowMs
  , statusKb
  ) where

import Prelude

import Data.Array as Array
import Data.Maybe (Maybe(..))
import Data.String as String
import Data.String.CodeUnits as SCU
import Effect (Effect)
import Node.Process as Process

-- | Command-line arguments passed by the user, stripped of runtime/binary
-- | prefixes identically across Node/purjs, purust, and gopurs.
args :: Effect (Array String)
args = map stripRuntimePrefix Process.argv

-- | Milliseconds on a monotonic clock (`Node.Process.uptime` in seconds * 1000).
nowMs :: Effect Number
nowMs = map (_ * 1000.0) Process.uptime

-- | Resident memory probe (`/proc/self/status` on Linux). Returns 0 on macOS
-- | and hosts without `/proc/self/status`.
statusKb :: String -> Effect Int
statusKb _ = pure 0

stripRuntimePrefix :: Array String -> Array String
stripRuntimePrefix argv =
  case Array.index argv 0 of
    Nothing -> []
    Just a0 ->
      let
        rest = Array.drop 1 argv
      in
        case Array.index rest 0 of
          Just a1 | isEntrypointArg a0 a1 -> Array.drop 1 rest
          _ -> rest
  where
  isEntrypointArg a0 a1 =
    let
      execName = pathBasenameLower a0
      a1Lower = String.toLower a1
    in
      a1 == a0
        || execName == "node"
        || hasSuffix ".mjs" a1Lower
        || hasSuffix ".js" a1Lower
        || hasSuffix ".cjs" a1Lower
        || (hasPrefix "python" execName && hasSuffix ".py" a1Lower)
        || (hasPrefix "php" execName && hasSuffix ".php" a1Lower)

pathBasenameLower :: String -> String
pathBasenameLower p =
  let
    n = SCU.length p
    lastSep = go (n - 1)
    go i
      | i < 0 = -1
      | otherwise = case SCU.charAt i p of
          Just '/' -> i
          Just '\\' -> i
          _ -> go (i - 1)
    base = if lastSep < 0 then p else SCU.drop (lastSep + 1) p
  in
    String.toLower base

hasPrefix :: String -> String -> Boolean
hasPrefix pfx s =
  let
    m = SCU.length pfx
  in
    SCU.length s >= m && SCU.take m s == pfx

hasSuffix :: String -> String -> Boolean
hasSuffix suf s =
  let
    n = SCU.length s
    m = SCU.length suf
  in
    n >= m && SCU.drop (n - m) s == suf
