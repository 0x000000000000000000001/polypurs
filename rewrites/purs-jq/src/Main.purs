module Main where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRec)
import Data.Array as Array
import Data.Either (Either(..))
import Data.Int as Int
import Data.List (List(..))
import Data.List as List
import Data.Maybe (fromMaybe)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Console (log)
import Jq as Jq
import Jq.Json (JValue(..), stringifyJson)

-- | Generates a deterministic JSON array of `n` order records with mixed types
-- | (Int, binary-exact Number, String, Boolean, Array, nested Object).
genOrdersJson :: Int -> String
genOrdersJson n = stringifyJson (JArr (tailRec go { i: 0, acc: Nil }))
  where
  regions = [ "north", "south", "east", "west" ]
  go st
    | st.i >= n = Done (Array.fromFoldable (List.reverse st.acc))
    | otherwise =
        let
          i = st.i
          reg = fromMaybe "north" (Array.index regions (mod i 4))
          active = mod i 3 /= 0
          amount = Int.toNumber (10 + mod (i * 17) 95)
          discount = Int.toNumber (mod i 4) * 0.125 -- binary-exact IEEE-754 fraction
          tags = JArr [ JStr ("t" <> show (mod i 5)), JStr reg ]
          rec = JObj
            [ Tuple "id" (JNum (Int.toNumber i))
            , Tuple "region" (JStr reg)
            , Tuple "active" (JBool active)
            , Tuple "amount" (JNum amount)
            , Tuple "discount" (JNum discount)
            , Tuple "tags" tags
            ]
        in
          Loop { i: i + 1, acc: Cons rec st.acc }

-- | Generates a deterministic nested JSON tree of branching factor 3 and given depth.
genTreeJson :: Int -> String
genTreeJson depth = stringifyJson (build 0 depth)
  where
  build seed d
    | d <= 0 =
        JObj
          [ Tuple "name" (JStr ("leaf_" <> show seed))
          , Tuple "price" (JNum (Int.toNumber (10 + mod (seed * 7) 90)))
          , Tuple "ok" (JBool (mod seed 2 == 0))
          ]
    | otherwise =
        JObj
          [ Tuple "name" (JStr ("node_" <> show seed))
          , Tuple "price" (JNum (Int.toNumber (20 + mod (seed * 13) 80)))
          , Tuple "children" (JArr [ build (seed * 3 + 1) (d - 1), build (seed * 3 + 2) (d - 1), build (seed * 3 + 3) (d - 1) ])
          ]

-- | Generates a deterministic array of pseudo-random integers for sorting & VM stress.
genIntArrayJson :: Int -> String
genIntArrayJson n = stringifyJson (JArr (tailRec go { i: 0, x: 12345, acc: Nil }))
  where
  go st
    | st.i >= n = Done (Array.fromFoldable (List.reverse st.acc))
    | otherwise =
        let
          -- Multiplier 25173 keeps (st.x * 25173 + 13849) <= 1,649,348,809 < 2^31 - 1
          x' = mod (st.x * 25173 + 13849) 65521
        in
          Loop { i: st.i + 1, x: x', acc: Cons (JNum (Int.toNumber (mod x' 500))) st.acc }

-- | Four deterministic workloads mirroring real-world jq / gojq usage.
q1FilterGroupAgg :: String
q1FilterGroupAgg =
  "[.[] | select(.active and .amount >= 25) | {region: .region, net: (.amount * (1 - .discount))}] | group_by(.region) | map({region: .[0].region, count: length, total: (map(.net) | add | round)})"

q2WalkTree :: String
q2WalkTree =
  "walk(if type == \"object\" and has(\"price\") then .price |= (. * 1.25 | round) elif type == \"string\" then ascii_upcase else . end) | [.. | numbers] | add"

q3VmQsortReduce :: String
q3VmQsortReduce =
  "def qsort: if length <= 1 then . else .[0] as $p | .[1:] | ([.[] | select(. < $p)] | qsort) + [$p] + ([.[] | select(. >= $p)] | qsort) end; qsort | . as $arr | (reduce range(0; length) as $i (0; . + $arr[$i])) as $s | {min: .[0], max: .[-1], mid: .[(length / 2 | floor)], sum: $s}"

q4UpdatePaths :: String
q4UpdatePaths =
  "(.[] | select(.active | not)) |= empty | .[].tags |= (map(ascii_upcase) | join(\":\")) | [.[].tags] | unique | length"

runWorkload :: String -> String -> String -> Effect Unit
runWorkload label query input = case Jq.run query input of
  Right outs -> log (label <> "=" <> Array.intercalate "|" outs)
  Left err -> log (label <> "=ERROR:" <> err)

main :: Effect Unit
main = do
  let orders = genOrdersJson 160
  let tree = genTreeJson 4
  let nums = genIntArrayJson 120
  runWorkload "W1_orders_agg" q1FilterGroupAgg orders
  runWorkload "W2_tree_walk" q2WalkTree tree
  runWorkload "W3_vm_qsort" q3VmQsortReduce nums
  runWorkload "W4_update_paths" q4UpdatePaths orders
