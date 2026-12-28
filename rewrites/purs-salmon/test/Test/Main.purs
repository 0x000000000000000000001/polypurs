module Test.Main (main) where

import Prelude

import Data.Array as Array
import Data.Foldable (foldl)
import Data.Lazy (Lazy)
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Effect (Effect)
import Effect.Console (log)
import Fixture (EdgeForm(..), Ext, Op, Shape(..), colliderCount, counts, dagOf, generateWith)
import Fixture.Mix (drawSalted, drawT, mulAddMod)
import Node.Process as Process
import Salmon.Op.Dag (Dag, dagEdges, dagOrder, dependantsOf, dependenciesOf, foldDag, fromMagma, leaves, roots, stuck)
import Salmon.Op.DagCompact as Compact
import Salmon.Op.Eval (expandLazy)
import Salmon.Op.Later (Later)
import Salmon.Op.Ref (Ref, bucketOf, mkRef, unRef)

type Check = { name :: String, ok :: Boolean, detail :: String }

assertEq :: forall a. Eq a => Show a => String -> a -> a -> Check
assertEq name actual expected =
  { name
  , ok: actual == expected
  , detail: if actual == expected then "ok" else "expected " <> show expected <> ", got " <> show actual
  }

drawTCases :: Array { seed :: Int, layer :: Int, p :: Int, j :: Int, expected :: Int }
drawTCases =
  [ { seed: 0, layer: 0, p: 0, j: 1, expected: 1 }
  , { seed: 0, layer: 0, p: 0, j: 7, expected: 3 }
  , { seed: 7, layer: 0, p: 0, j: 6, expected: 4 }
  , { seed: 7, layer: 0, p: 0, j: 7, expected: 5 }
  , { seed: 7, layer: 1, p: 3, j: 6, expected: 1 }
  , { seed: 7, layer: 1, p: 3, j: 7, expected: 4 }
  , { seed: 42, layer: 10, p: 5, j: 31, expected: 22 }
  , { seed: 42, layer: 999, p: 7, j: 12, expected: 10 }
  , { seed: 123456, layer: 54321, p: 15, j: 31, expected: 16 }
  , { seed: 2147483647, layer: 100000, p: 31, j: 31, expected: 3 }
  , { seed: 7, layer: 12499, p: 7, j: 6, expected: 3 }
  , { seed: 7, layer: 12499, p: 7, j: 7, expected: 1 }
  , { seed: 1, layer: 0, p: 0, j: 100000, expected: 4677 }
  , { seed: 999999, layer: 888888, p: 777777, j: 1000000, expected: 811807 }
  , { seed: 0, layer: 1, p: 2, j: 32767, expected: 8784 }
  , { seed: 0, layer: 1, p: 2, j: 32768, expected: 2283 }
  , { seed: 0, layer: 1, p: 2, j: 65535, expected: 60559 }
  , { seed: 0, layer: 1, p: 2, j: 65536, expected: 19118 }
  , { seed: 7, layer: 123, p: 456, j: 2147483647, expected: 147936288 }
  , { seed: 7, layer: 0, p: 1, j: 2, expected: 2 }
  , { seed: 7, layer: 0, p: 6, j: 3, expected: 2 }
  , { seed: 7, layer: 101, p: 1, j: 5, expected: 4 }
  , { seed: 7, layer: 101, p: 6, j: 6, expected: 4 }
  , { seed: 7, layer: 202, p: 1, j: 8, expected: 8 }
  , { seed: 7, layer: 202, p: 6, j: 9, expected: 2 }
  , { seed: 7, layer: 303, p: 1, j: 11, expected: 6 }
  , { seed: 7, layer: 303, p: 6, j: 12, expected: 4 }
  , { seed: 24, layer: 0, p: 1, j: 9, expected: 1 }
  , { seed: 24, layer: 0, p: 6, j: 10, expected: 7 }
  , { seed: 24, layer: 101, p: 1, j: 12, expected: 2 }
  , { seed: 24, layer: 101, p: 6, j: 13, expected: 4 }
  , { seed: 24, layer: 202, p: 1, j: 15, expected: 6 }
  , { seed: 24, layer: 202, p: 6, j: 16, expected: 13 }
  , { seed: 24, layer: 303, p: 1, j: 18, expected: 11 }
  , { seed: 24, layer: 303, p: 6, j: 19, expected: 6 }
  , { seed: 41, layer: 0, p: 1, j: 16, expected: 1 }
  , { seed: 41, layer: 0, p: 6, j: 17, expected: 3 }
  , { seed: 41, layer: 101, p: 1, j: 19, expected: 13 }
  , { seed: 41, layer: 101, p: 6, j: 20, expected: 17 }
  , { seed: 41, layer: 202, p: 1, j: 22, expected: 14 }
  , { seed: 41, layer: 202, p: 6, j: 23, expected: 20 }
  , { seed: 41, layer: 303, p: 1, j: 25, expected: 3 }
  , { seed: 41, layer: 303, p: 6, j: 26, expected: 26 }
  , { seed: 58, layer: 0, p: 1, j: 23, expected: 6 }
  , { seed: 58, layer: 0, p: 6, j: 24, expected: 3 }
  , { seed: 58, layer: 101, p: 1, j: 26, expected: 10 }
  , { seed: 58, layer: 101, p: 6, j: 27, expected: 20 }
  , { seed: 58, layer: 202, p: 1, j: 29, expected: 17 }
  , { seed: 58, layer: 202, p: 6, j: 30, expected: 1 }
  , { seed: 58, layer: 303, p: 1, j: 2, expected: 1 }
  , { seed: 58, layer: 303, p: 6, j: 3, expected: 1 }
  , { seed: 75, layer: 0, p: 1, j: 30, expected: 23 }
  , { seed: 75, layer: 0, p: 6, j: 31, expected: 1 }
  , { seed: 75, layer: 101, p: 1, j: 3, expected: 3 }
  , { seed: 75, layer: 101, p: 6, j: 4, expected: 1 }
  , { seed: 75, layer: 202, p: 1, j: 6, expected: 3 }
  , { seed: 75, layer: 202, p: 6, j: 7, expected: 6 }
  , { seed: 75, layer: 303, p: 1, j: 9, expected: 5 }
  , { seed: 75, layer: 303, p: 6, j: 10, expected: 7 }
  ]

drawSaltedCases :: Array { seed :: Int, which :: Int, others :: Int, expected :: Int }
drawSaltedCases =
  [ { seed: 0, which: 0, others: 1, expected: 0 }
  , { seed: 0, which: 1, others: 1, expected: 0 }
  , { seed: 7, which: 0, others: 99999, expected: 938 }
  , { seed: 7, which: 1, others: 99999, expected: 41974 }
  , { seed: 7, which: 0, others: 30000, expected: 17288 }
  , { seed: 7, which: 1, others: 30000, expected: 6142 }
  , { seed: 0, which: 0, others: 32767, expected: 3806 }
  , { seed: 0, which: 0, others: 32768, expected: 17993 }
  , { seed: 0, which: 1, others: 65536, expected: 44178 }
  , { seed: 42, which: 0, others: 1000000, expected: 595617 }
  , { seed: 42, which: 1, others: 1000000, expected: 473787 }
  , { seed: 123456789, which: 0, others: 2147483647, expected: 582061543 }
  , { seed: 123456789, which: 1, others: 2147483647, expected: 125988847 }
  , { seed: 2147483647, which: 0, others: 2147483647, expected: 1630859749 }
  , { seed: 2147483647, which: 1, others: 2147483647, expected: 205295872 }
  , { seed: 99, which: 0, others: 2, expected: 1 }
  , { seed: 99, which: 1, others: 2, expected: 0 }
  , { seed: 99, which: 2, others: 1000, expected: 100 }
  , { seed: 0, which: 0, others: 1000, expected: 905 }
  , { seed: 0, which: 1, others: 1000, expected: 306 }
  , { seed: 97, which: 0, others: 14107, expected: 3939 }
  , { seed: 97, which: 1, others: 14107, expected: 8807 }
  , { seed: 194, which: 0, others: 27214, expected: 13637 }
  , { seed: 194, which: 1, others: 27214, expected: 3376 }
  , { seed: 291, which: 0, others: 40321, expected: 17850 }
  , { seed: 291, which: 1, others: 40321, expected: 31477 }
  , { seed: 388, which: 0, others: 53428, expected: 47952 }
  , { seed: 388, which: 1, others: 53428, expected: 44700 }
  , { seed: 485, which: 0, others: 66535, expected: 5715 }
  , { seed: 485, which: 1, others: 66535, expected: 8342 }
  , { seed: 582, which: 0, others: 79642, expected: 67425 }
  , { seed: 582, which: 1, others: 79642, expected: 65875 }
  , { seed: 679, which: 0, others: 92749, expected: 50603 }
  , { seed: 679, which: 1, others: 92749, expected: 56435 }
  , { seed: 776, which: 0, others: 105856, expected: 98566 }
  , { seed: 776, which: 1, others: 105856, expected: 5146 }
  , { seed: 873, which: 0, others: 118963, expected: 74035 }
  , { seed: 873, which: 1, others: 118963, expected: 118237 }
  , { seed: 970, which: 0, others: 132070, expected: 51383 }
  , { seed: 970, which: 1, others: 132070, expected: 50248 }
  , { seed: 1067, which: 0, others: 145177, expected: 112050 }
  , { seed: 1067, which: 1, others: 145177, expected: 44931 }
  , { seed: 1164, which: 0, others: 158284, expected: 51992 }
  , { seed: 1164, which: 1, others: 158284, expected: 55161 }
  , { seed: 1261, which: 0, others: 171391, expected: 120655 }
  , { seed: 1261, which: 1, others: 171391, expected: 151555 }
  , { seed: 1358, which: 0, others: 184498, expected: 67975 }
  , { seed: 1358, which: 1, others: 184498, expected: 45278 }
  ]

mulAddModCases :: Array { a :: Int, x :: Int, b :: Int, m :: Int, expected :: Int }
mulAddModCases =
  [ { a: 0, x: 0, b: 0, m: 1, expected: 0 }
  , { a: 1, x: 1, b: 0, m: 2, expected: 1 }
  , { a: 100000, x: 100000, b: 99999, m: 999983, expected: 269999 }
  , { a: 65535, x: 65535, b: 65535, m: 65537, expected: 2 }
  , { a: 65536, x: 65536, b: 0, m: 1000003, expected: 954414 }
  , { a: 1234567, x: 7654321, b: 9876543, m: 30000, expected: 550 }
  , { a: 2147483646, x: 2147483646, b: 2147483646, m: 2147483647, expected: 0 }
  , { a: 2147483647, x: 2147483647, b: 2147483647, m: 2147483647, expected: 0 }
  , { a: 1073741824, x: 1073741824, b: 1073741823, m: 2147483647, expected: 1610612735 }
  , { a: 999983, x: 1000003, b: 12345, m: 32767, expected: 19400 }
  , { a: 999983, x: 1000003, b: 12345, m: 32768, expected: 8326 }
  , { a: 999983, x: 1000003, b: 12345, m: 1000000007, expected: 986005301 }
  , { a: 50000, x: 10000, b: 0, m: 30000, expected: 20000 }
  , { a: 154729, x: 75537, b: 99991, m: 130003, expected: 74752 }
  , { a: 259458, x: 141074, b: 199982, m: 230006, expected: 53040 }
  , { a: 364187, x: 206611, b: 299973, m: 330009, expected: 318149 }
  , { a: 468916, x: 272148, b: 399964, m: 430012, expected: 290292 }
  , { a: 573645, x: 337685, b: 499955, m: 530015, expected: 339535 }
  , { a: 678374, x: 403222, b: 599946, m: 630018, expected: 375896 }
  , { a: 783103, x: 468759, b: 699937, m: 730021, expected: 599390 }
  , { a: 887832, x: 534296, b: 799928, m: 830024, expected: 530008 }
  , { a: 992561, x: 599833, b: 899919, m: 930027, expected: 77750 }
  , { a: 1097290, x: 665370, b: 999910, m: 1030030, expected: 12640 }
  , { a: 1202019, x: 730907, b: 1099901, m: 1130033, expected: 704690 }
  , { a: 1306748, x: 796444, b: 1199892, m: 1230036, expected: 893864 }
  , { a: 1411477, x: 861981, b: 1299883, m: 1330039, expected: 1180180 }
  , { a: 1516206, x: 927518, b: 1399874, m: 1430042, expected: 733614 }
  , { a: 1620935, x: 993055, b: 1499865, m: 1530045, expected: 1384220 }
  , { a: 1725664, x: 1058592, b: 1599856, m: 1630048, expected: 471920 }
  , { a: 1830393, x: 1124129, b: 1699847, m: 1730051, expected: 1456816 }
  , { a: 1935122, x: 1189666, b: 1799838, m: 1830054, expected: 1278818 }
  , { a: 2039851, x: 1255203, b: 1899829, m: 1930057, expected: 1867983 }
  ]

refCases :: Array { kind :: String, key :: String, expectedHash :: String, expectedBucket :: Int }
refCases =
  [ { kind: "", key: "", expectedHash: "CX8bdNs4Esg", expectedBucket: 6224391 }
  , { kind: "demo", key: "base", expectedHash: "KfQ0Xl4Q68I", expectedBucket: 767494183 }
  , { kind: "demo", key: "disk", expectedHash: "JNToqd-5scs", expectedBucket: 190181287 }
  , { kind: "demo", key: "db-main", expectedHash: "KUw21_UuujA", expectedBucket: 949534515 }
  , { kind: "demo", key: "user-alice", expectedHash: "Ihh-GhNCnUA", expectedBucket: 809396746 }
  , { kind: "graph-fixture", key: "0", expectedHash: "PSmaY-LIgfL", expectedBucket: 188602657 }
  , { kind: "graph-fixture", key: "1", expectedHash: "ILquwvYCTC2", expectedBucket: 500097079 }
  , { kind: "graph-fixture", key: "42", expectedHash: "AI51QBMyVlM", expectedBucket: 440764402 }
  , { kind: "graph-fixture", key: "99999", expectedHash: "Phhjq0XTrjc", expectedBucket: 455208537 }
  , { kind: "graph-fixture", key: "1000000", expectedHash: "E0iERT_Uzsp", expectedBucket: 201992977 }
  , { kind: "a", key: "b", expectedHash: "Os4yDjGLVl-", expectedBucket: 365344728 }
  , { kind: "ab", key: "", expectedHash: "OIIUJbfj7Tt", expectedBucket: 602333889 }
  , { kind: "", key: "ab", expectedHash: "C8F19xfI_7w", expectedBucket: 155627246 }
  , { kind: "kind", key: "key-with-dashes_and_123", expectedHash: "KIV7M0cBakJ", expectedBucket: 808014470 }
  , { kind: "unicode-latin", key: "café naïve résumé", expectedHash: "AKtL_zu-NeG", expectedBucket: 832458192 }
  , { kind: "unicode-cjk", key: "日本語テスト", expectedHash: "GW09ksXw5KR", expectedBucket: 116313553 }
  , { kind: "unicode-emoji", key: "salmon 🐟🦀🚀", expectedHash: "PJp9w4sQWDb", expectedBucket: 1061619393 }
  , { kind: "unicode-mix", key: "αβγ-漢字-🎉-z", expectedHash: "ERpuwsUBmRJ", expectedBucket: 967069584 }
  ]

type Sum = { a :: Int, b :: Int }

zeroSum :: Sum
zeroSum = { a: 7, b: 11 }

feed :: Sum -> Int -> Sum
feed s x =
  { a: (s.a * 1009 + (x `mod` 999983)) `mod` 999983
  , b: (s.b * 2003 + (x `mod` 1000003)) `mod` 1000003
  }

showSum :: Sum -> String
showSum s = show s.a <> "-" <> show s.b

sameAct :: forall r. { shorthand :: String, extension :: { help :: String | r } } -> { shorthand :: String, extension :: { help :: String | r } } -> Boolean
sameAct x y = x.shorthand == y.shorthand && x.extension.help == y.extension.help

describeRound1 :: Dag Ext -> String
describeRound1 dag =
  show (Map.size dag.nodes)
    <> ":" <> show (foldl (\k ds -> k + List.length ds) 0 dag.dependencies)
    <> ":" <> show (List.length (roots dag))
    <> ":" <> show (List.length (leaves dag))
    <> ":" <> showSum (foldl (\s r -> feed s (numOf r)) zeroSum (dagOrder dag))
    <> ":" <> showSum (adj dependenciesOf)
    <> ":" <> showSum (adj dependantsOf)
    <> ":" <> show (List.length dag.conflicts)
    <> ":" <> showSum conflictSum
  where
  numOf :: Ref -> Int
  numOf r = case Map.lookup r dag.nodes of
    Just act -> act.extension.num
    Nothing -> -1
  adj side =
    foldl (\s r -> feed (foldl (\s' d -> feed s' (numOf d + 1)) (feed s (numOf r + 1)) (side dag r)) 0) zeroSum (dagOrder dag)
  conflictSum = foldl
    (\s c -> feed (feed s c.kept.extension.num) (if c.kept.extension.help == "graph fixture node" then 1 else 2))
    zeroSum
    dag.conflicts

describeCompact :: Compact.Dag Ext -> String
describeCompact dag =
  show (Compact.nodeCount dag)
    <> ":" <> show (Compact.edgeCount dag)
    <> ":" <> show (Array.length (Compact.roots dag))
    <> ":" <> show (Array.length (Compact.leaves dag))
    <> ":" <> showSum (foldl (\s i -> feed s (num i)) zeroSum dag.order)
    <> ":" <> showSum (adj (Compact.dependenciesOf dag))
    <> ":" <> showSum (adj (Compact.dependantsOf dag))
    <> ":" <> show (List.length dag.conflicts)
    <> ":" <> showSum conflictSum
  where
  num i = case Array.index dag.acts i of
    Just act -> act.extension.num
    Nothing -> -1
  adj side =
    foldl (\s i -> feed (foldl (\s' d -> feed s' (num d + 1)) (feed s (num i + 1)) (side i)) 0) zeroSum dag.order
  conflictSum = foldl
    (\s c -> feed (feed s c.kept.extension.num) (if c.kept.extension.help == "graph fixture node" then 1 else 2))
    zeroSum
    dag.conflicts

checkGraph :: String -> Shape -> Int -> Int -> Int -> EdgeForm -> Array Check
checkGraph label shape size seed perMille edges =
  let
    opts = { edges, collisionsPerMille: perMille }
    rootLazy = generateWith opts shape size seed :: Op Lazy
    rootLater = generateWith opts shape size seed :: Op Later
    d1 = foldDag sameAct (expandLazy rootLazy)
    d2 = Compact.foldDag sameAct rootLater
    expected = counts shape size
    s1 = describeRound1 d1
    s2 = describeCompact d2
    rebuilt1 = fromMagma d1.nodes (dagEdges d1)
    rebuilt2 = Compact.fromEdges { refs: d2.refs, acts: d2.acts, index: d2.index } (Compact.edgeList d2)
    baseChecks =
      [ assertEq (label <> " round1==compact") s1 s2
      , assertEq (label <> " nodes") (Map.size d1.nodes) expected.nodes
      , assertEq (label <> " edges") (Set.size (dagEdges d1)) expected.edges
      , assertEq (label <> " colliders") (List.length d1.conflicts) (colliderCount opts shape size)
      , assertEq (label <> " stuck1") (Set.size (stuck dependenciesOf d1)) 0
      , assertEq (label <> " stuck2") (Array.length (Compact.stuck _.dependencies _.dependants d2)) 0
      , assertEq (label <> " fromMagma1") (Set.size (dagEdges rebuilt1)) expected.edges
      , assertEq (label <> " fromEdges2") rebuilt2.dependencies.to d2.dependencies.to
      ]
  in
    if perMille == 0 then
      Array.snoc baseChecks (assertEq (label <> " dagOf==round1") (describeRound1 (dagOf rootLazy)) s1)
    else
      baseChecks

main :: Effect Unit
main = do
  let
    cDrawT = Array.mapWithIndex
      (\i c -> assertEq ("drawT#" <> show i) (drawT c.seed c.layer c.p c.j) c.expected)
      drawTCases
    cDrawSalted = Array.mapWithIndex
      (\i c -> assertEq ("drawSalted#" <> show i) (drawSalted c.seed c.which c.others) c.expected)
      drawSaltedCases
    cMulAddMod = Array.mapWithIndex
      (\i c -> assertEq ("mulAddMod#" <> show i) (mulAddMod c.a c.x c.b c.m) c.expected)
      mulAddModCases
    cRefHash = Array.mapWithIndex
      (\i c -> assertEq ("refHash#" <> show i) (unRef (mkRef c.kind c.key)) c.expectedHash)
      refCases
    cRefBucket = Array.mapWithIndex
      (\i c -> assertEq ("refBucket#" <> show i) (bucketOf (mkRef c.kind c.key)) c.expectedBucket)
      refCases
    cGraphs = Array.concat
      [ checkGraph "chain-200-v" Chain 200 7 0 AsVertices
      , checkGraph "fan-200-v" Fan 200 7 0 AsVertices
      , checkGraph "tree2-200-c" (Tree 2) 200 7 0 AsConnect
      , checkGraph "diamonds2-200-o" (Diamonds 2) 200 7 0 AsOverlay
      , checkGraph "layered8x2-200-v" (Layered 8 2) 200 7 0 AsVertices
      , checkGraph "random8x3-200-v" (RandomLayered 8 3) 200 7 0 AsVertices
      , checkGraph "random8x3-200-coll100" (RandomLayered 8 3) 200 7 100 AsVertices
      , checkGraph "dense32-161-v" (Layered 32 32) 161 7 0 AsVertices
      ]
    allChecks = Array.concat [ cDrawT, cDrawSalted, cMulAddMod, cRefHash, cRefBucket, cGraphs ]
    failures = Array.filter (not <<< _.ok) allChecks
  if Array.null failures then
    log ("PASS: " <> show (Array.length allChecks) <> "/" <> show (Array.length allChecks) <> " checks passed")
  else do
    log ("FAIL: " <> show (Array.length failures) <> "/" <> show (Array.length allChecks) <> " checks failed")
    forEach failures \f -> log ("  FAIL " <> f.name <> ": " <> f.detail)
    Process.exit' 1
  where
  forEach :: forall a. Array a -> (a -> Effect Unit) -> Effect Unit
  forEach xs f = go 0
    where
    go i = case Array.index xs i of
      Nothing -> pure unit
      Just x -> f x *> go (i + 1)
