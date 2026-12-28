module Test.Fuzzer
  ( FuzzCase
  , fuzzCases
  ) where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRec)
import Data.Array as Array
import Data.Int as Int
import Data.List (List(..))
import Data.List as List
import Data.Maybe (fromMaybe)
import Data.String.Common as SC
import Data.Tuple (Tuple(..))
import Jq.Json (JValue(..), objFromPairs, stringifyJson)

type FuzzCase =
  { name :: String
  , query :: String
  , input :: String
  }

-- | Overflow-safe 32-bit LCG (max product 65520 * 25173 + 13849 = 1,649,348,809 < 2^31 - 1).
-- | Always keeps dividends non-negative so all 6 backends produce bit-identical sequences.
newtype Rng = Rng Int

nextRng :: Rng -> Tuple Int Rng
nextRng (Rng s) =
  let
    s' = mod (s * 25173 + 13849) 65521
  in
    Tuple s' (Rng s')

randInt :: Int -> Rng -> Tuple Int Rng
randInt n r
  | n <= 1 = Tuple 0 r
  | otherwise =
      let
        Tuple v r' = nextRng r
      in
        Tuple (mod v n) r'

randRange :: Int -> Int -> Rng -> Tuple Int Rng
randRange lo hi r =
  let
    Tuple d r' = randInt (hi - lo + 1) r
  in
    Tuple (lo + d) r'

randPick :: forall a. a -> Array a -> Rng -> Tuple a Rng
randPick def arr r =
  let
    Tuple idx r' = randInt (Array.length arr) r
  in
    Tuple (fromMaybe def (Array.index arr idx)) r'

-- | Standard vocabularies for generated JSON values and queries.
keyPool :: Array String
keyPool = [ "a", "b", "c", "d", "k", "x", "y", "items", "meta", "val" ]

asciiStrPool :: Array String
asciiStrPool =
  [ ""
  , "a"
  , "ab"
  , "aba"
  , "ababa"
  , "hello"
  , "world"
  , "foo,bar,baz"
  , "pre_mid_suf"
  , "HeLLo 123"
  , "a b c"
  , "x\"y\\z"
  , "line1\nline2\tend"
  , "a'b'c"
  , "<tag>&\"q\"</tag>"
  ]

unicodeStrPool :: Array String
unicodeStrPool =
  [ "a"
  , "hello world"
  , "café"
  , "aé😀纯"
  , "日本語"
  , "x\"y\\z"
  , "a&b<c>'d'"
  , "tab\tnew\nline"
  , ""
  ]

binExactNums :: Array Number
binExactNums = [ -10.0, -3.5, -2.0, -1.25, -0.5, 0.0, 0.25, 0.5, 1.0, 1.5, 2.0, 3.0, 4.5, 7.0, 10.0, 16.0, 42.0 ]

-- | Generates a random JValue up to `depth`.
genJValue :: Int -> Rng -> Tuple JValue Rng
genJValue depth r0
  | depth <= 0 = genScalar r0
  | otherwise =
      let
        Tuple tag r1 = randInt 10 r0
      in
        if tag < 4 then genScalar r1
        else if tag < 7 then genJArray (depth - 1) 4 r1
        else genJObject (depth - 1) 4 r1

genScalar :: Rng -> Tuple JValue Rng
genScalar r0 =
  let
    Tuple tag r1 = randInt 6 r0
  in
    case tag of
      0 -> Tuple JNull r1
      1 -> Tuple (JBool true) r1
      2 -> Tuple (JBool false) r1
      3 ->
        let Tuple n r2 = randPick 0.0 binExactNums r1 in
        Tuple (JNum n) r2
      4 ->
        let Tuple i r2 = randRange (-8) 12 r1 in
        Tuple (JNum (Int.toNumber i)) r2
      _ ->
        let Tuple s r2 = randPick "a" asciiStrPool r1 in
        Tuple (JStr s) r2

genJArray :: Int -> Int -> Rng -> Tuple JValue Rng
genJArray depth maxLen r0 =
  let
    Tuple len r1 = randRange 0 maxLen r0
    res = tailRec go { rem: len, r: r1, acc: Nil }
  in
    Tuple (JArr (Array.fromFoldable (List.reverse res.acc))) res.r
  where
  go st
    | st.rem <= 0 = Done st
    | otherwise =
        let Tuple v r' = genJValue depth st.r in
        Loop { rem: st.rem - 1, r: r', acc: Cons v st.acc }

genJObject :: Int -> Int -> Rng -> Tuple JValue Rng
genJObject depth maxLen r0 =
  let
    Tuple len r1 = randRange 0 maxLen r0
    res = tailRec go { rem: len, r: r1, acc: Nil }
  in
    Tuple (JObj (objFromPairs (Array.fromFoldable (List.reverse res.acc)))) res.r
  where
  go st
    | st.rem <= 0 = Done st
    | otherwise =
        let
          Tuple k r1 = randPick "a" keyPool st.r
          Tuple v r2 = genJValue depth r1
        in
          Loop { rem: st.rem - 1, r: r2, acc: Cons (Tuple k v) st.acc }

genStructuredDoc :: Rng -> Tuple JValue Rng
genStructuredDoc r0 =
  let
    Tuple aVal r1 = genJArray 1 4 r0
    Tuple bVal r2 = genJObject 1 3 r1
    Tuple cVal r3 = genJValue 1 r2
    Tuple nVal r4 = randRange (-5) 10 r3
    Tuple sVal r5 = randPick "ababa" asciiStrPool r4
    Tuple flag r6 = randInt 2 r5
    doc = JObj
      [ Tuple "a" aVal
      , Tuple "b" bVal
      , Tuple "c" cVal
      , Tuple "n" (JNum (Int.toNumber nVal))
      , Tuple "s" (JStr sVal)
      , Tuple "ok" (JBool (flag == 1))
      ]
  in
    Tuple doc r6

genRecordArray :: Rng -> Tuple JValue Rng
genRecordArray r0 =
  let
    Tuple len r1 = randRange 0 7 r0
    res = tailRec go { rem: len, r: r1, acc: Nil }
  in
    Tuple (JArr (Array.fromFoldable (List.reverse res.acc))) res.r
  where
  cats = [ "alpha", "beta", "gamma", "delta" ]
  go st
    | st.rem <= 0 = Done st
    | otherwise =
        let
          Tuple cat r1 = randPick "alpha" cats st.r
          Tuple v r2 = randRange (-6) 15 r1
          Tuple w r3 = randPick 1.0 binExactNums r2
          Tuple okInt r4 = randInt 2 r3
          Tuple tag1 r5 = randPick "a" keyPool r4
          Tuple tag2 r6 = randPick "b" keyPool r5
          rec = JObj
            [ Tuple "cat" (JStr cat)
            , Tuple "v" (JNum (Int.toNumber v))
            , Tuple "w" (JNum w)
            , Tuple "ok" (JBool (okInt == 1))
            , Tuple "tags" (JArr [ JStr tag1, JStr tag2 ])
            ]
        in
          Loop { rem: st.rem - 1, r: r6, acc: Cons rec st.acc }

genTree :: Int -> Rng -> Tuple JValue Rng
genTree depth r0
  | depth <= 0 =
      let
        Tuple v r1 = randRange (-5) 12 r0
        Tuple tag r2 = randInt 3 r1
      in
        case tag of
          0 -> Tuple (JObj [ Tuple "v" (JNum (Int.toNumber v)), Tuple "next" JNull ]) r2
          1 -> Tuple (JObj [ Tuple "v" (JNum (Int.toNumber v)), Tuple "leaf" (JBool true) ]) r2
          _ -> Tuple (JNum (Int.toNumber v)) r2
  | otherwise =
      let
        Tuple v r1 = randRange (-5) 12 r0
        Tuple c1 r2 = genTree (depth - 1) r1
        Tuple c2 r3 = genTree (depth - 1) r2
        Tuple kind r4 = randInt 3 r3
      in
        case kind of
          0 -> Tuple (JObj [ Tuple "v" (JNum (Int.toNumber v)), Tuple "next" c1 ]) r4
          1 -> Tuple (JObj [ Tuple "v" (JNum (Int.toNumber v)), Tuple "children" (JArr [ c1, c2 ]) ]) r4
          _ -> Tuple (JArr [ c1, JNull, c2 ]) r4

genPathArrayLit :: Rng -> Tuple String Rng
genPathArrayLit r0 =
  let
    Tuple len r1 = randRange 1 3 r0
    res = tailRec go { rem: len, r: r1, acc: Nil }
  in
    Tuple ("[" <> SC.joinWith "," (Array.fromFoldable (List.reverse res.acc)) <> "]") res.r
  where
  go st
    | st.rem <= 0 = Done st
    | otherwise =
        let
          Tuple kind r1 = randInt 4 st.r
        in
          case kind of
            0 ->
              let Tuple k r2 = randPick "a" [ "a", "b", "c", "x", "y" ] r1 in
              Loop { rem: st.rem - 1, r: r2, acc: Cons ("\"" <> k <> "\"") st.acc }
            1 ->
              let Tuple idx r2 = randRange 0 3 r1 in
              Loop { rem: st.rem - 1, r: r2, acc: Cons (show idx) st.acc }
            2 ->
              let Tuple idx r2 = randRange (-2) 2 r1 in
              Loop { rem: st.rem - 1, r: r2, acc: Cons (show idx) st.acc }
            _ ->
              let
                Tuple s r2 = randPick "0" [ "0", "1", "-2", "null" ] r1
                Tuple e r3 = randPick "2" [ "1", "2", "3", "null" ] r2
              in
                Loop { rem: st.rem - 1, r: r3, acc: Cons ("{\"start\":" <> s <> ",\"end\":" <> e <> "}") st.acc }

-- | Family 1 (50 cases): Nested Path Expressions, path(...), getpath, pick
genFamily1Path :: Int -> Rng -> Tuple FuzzCase Rng
genFamily1Path idx r0 =
  let
    Tuple doc r1 = genStructuredDoc r0
    Tuple k1 r2 = randPick "a" [ "a", "b", "c", "n", "s", "z" ] r1
    Tuple k2 r3 = randPick "b" [ "a", "b", "c", "x", "y" ] r2
    Tuple i1 r4 = randRange (-3) 3 r3
    Tuple s1 r5 = randPick "1" [ "0", "1", "-2", "null" ] r4
    Tuple e1 r6 = randPick "3" [ "1", "2", "3", "null" ] r5
    Tuple limN r7 = randRange 0 3 r6
    Tuple nthN r8 = randRange 0 2 r7
    Tuple variant r9 = randInt 10 r8
    query = case variant of
      0 -> "[path(." <> k1 <> "?, ." <> k2 <> "?)]"
      1 -> "[path(.a[" <> show i1 <> "]?, .b." <> k2 <> "?)]"
      2 -> "[path(.a[" <> s1 <> ":" <> e1 <> "]?)]"
      3 -> "[path(.a[" <> s1 <> ":" <> e1 <> "]?[" <> show (mod (idx + 1) 2) <> "]?)]"
      4 -> "[path(limit(" <> show limN <> "; .a[]?))]"
      5 -> "[path(nth(" <> show nthN <> "; .a[]?))]"
      6 -> "[path(first(.a[]?), first(.b[]?))]"
      7 -> "[path(getpath([\"" <> k1 <> "\"]), getpath([\"a\", " <> show i1 <> "])?)]"
      8 -> "pick(." <> k1 <> ", .b." <> k2 <> ", .a[0]?)"
      _ -> "[path(label $out | .a[]? | if . == null then break $out else . end)]"
  in
    Tuple { name: "fuzz_path_" <> show idx, query, input: stringifyJson doc } r9

-- | Family 2 (50 cases): setpath, delpaths, del with nested array/object creation & slices
genFamily2SetDel :: Int -> Rng -> Tuple FuzzCase Rng
genFamily2SetDel idx r0 =
  let
    Tuple baseChoice r1 = randInt 4 r0
    Tuple doc r2 = case baseChoice of
      0 -> Tuple JNull r1
      1 -> Tuple (JObj []) r1
      2 -> genJArray 1 4 r1
      _ -> genStructuredDoc r1
    Tuple k1 r3 = randPick "a" [ "a", "b", "c", "x" ] r2
    Tuple k2 r4 = randPick "b" [ "a", "b", "y", "z" ] r3
    Tuple pIdx r5 = randRange 0 4 r4
    Tuple nIdx r6 = randRange (-2) 3 r5
    Tuple pLit1 r7 = genPathArrayLit r6
    Tuple pLit2 r8 = genPathArrayLit r7
    Tuple variant r9 = randInt 10 r8
    query = case variant of
      0 -> "try setpath([\"" <> k1 <> "\", " <> show pIdx <> ", \"" <> k2 <> "\"]; " <> show idx <> ") catch \"ERR\""
      1 -> "try setpath([" <> show pIdx <> ", \"" <> k1 <> "\", " <> show (mod idx 3) <> "]; true) catch \"ERR\""
      2 -> "try setpath([{\"start\":1,\"end\":3}]; [9,8]) catch \"ERR\""
      3 -> "try setpath([{\"start\":null,\"end\":2}]; [7]) catch \"ERR\""
      4 -> "try setpath([{\"start\":1,\"end\":4}, 0]; 99) catch \"ERR\""
      5 -> "try setpath(" <> pLit1 <> "; 42) catch \"ERR\""
      6 -> "try delpaths([" <> pLit1 <> ", " <> pLit2 <> "]) catch \"ERR\""
      7 -> "try del(." <> k1 <> "?, .[" <> show nIdx <> "]?) catch \"ERR\""
      8 -> "try del(.[1:3]?, .[0]?) catch \"ERR\""
      _ -> "try (setpath([\"" <> k1 <> "\", 1, \"" <> k2 <> "\"]; 10) | del(." <> k1 <> "[0])) catch \"ERR\""
  in
    Tuple { name: "fuzz_setdel_" <> show idx, query, input: stringifyJson doc } r9

-- | Family 3 (50 cases): Update operators (|=, |= empty, =, +=, -=, *=, //=)
genFamily3Update :: Int -> Rng -> Tuple FuzzCase Rng
genFamily3Update idx r0 =
  let
    Tuple doc r1 = genStructuredDoc r0
    Tuple arr r2 = genJArray 1 5 r1
    Tuple k1 r3 = randPick "a" [ "a", "b", "c", "n", "z" ] r2
    Tuple i1 r4 = randRange 0 3 r3
    Tuple i2 r5 = randRange 0 3 r4
    Tuple delta r6 = randRange (-4) 6 r5
    Tuple variant r7 = randInt 10 r6
    Tuple inp query = case variant of
      0 -> Tuple doc ("." <> k1 <> " |= if type == \"number\" then . + " <> show delta <> " else . end")
      1 -> Tuple arr ("(.[] | select(type == \"number\" and . < " <> show delta <> ")) |= empty")
      2 -> Tuple arr ("(.[" <> show i1 <> "], .[" <> show i2 <> "]) |= if . == null then empty else . end")
      3 -> Tuple doc ("try (.a[1:3] |= reverse) catch \"ERR\"")
      4 -> Tuple doc ("try (.a[1:3] |= empty) catch \"ERR\"")
      5 -> Tuple doc (".n += " <> show delta <> " | .z //= 99")
      6 -> Tuple doc ("." <> k1 <> " = (1, 2)")
      7 -> Tuple arr ("try (nth(1; .[]) |= if type == \"number\" then . * 2 else \"x\" end) catch \"ERR\"")
      8 -> Tuple arr ("limit(2; .[]) |= if . == null then empty else . end")
      _ -> Tuple doc ("(.. | select(type == \"null\")) |= empty")
  in
    Tuple { name: "fuzz_upd_" <> show idx, query, input: stringifyJson inp } r7

-- | Family 4 (50 cases): label/break, limit, first/last/nth, isempty, range
genFamily4Ctrl :: Int -> Rng -> Tuple FuzzCase Rng
genFamily4Ctrl idx r0 =
  let
    Tuple n1 r1 = randRange 0 5 r0
    Tuple n2 r2 = randRange 1 4 r1
    Tuple stopV r3 = randRange 1 5 r2
    Tuple limN r4 = randPick "2" [ "0", "1", "2", "3", "1.5", "-1" ] r3
    Tuple nthN r5 = randPick "1" [ "0", "1", "2", "0.5", "4" ] r4
    Tuple rStart r6 = randRange (-3) 3 r5
    Tuple rStep r7 = randPick 1 [ -2, -1, 1, 2, 3 ] r6
    Tuple variant r8 = randInt 10 r7
    rEnd = if rStep > 0 then rStart + rStep * (n2 + 1) else rStart + rStep * (n2 + 1)
    query = case variant of
      0 -> "[label $out | range(" <> show (n1 + 3) <> ") | if . == " <> show stopV <> " then break $out else . * 2 end]"
      1 -> "[label $a | range(3) as $i | [label $b | range(4) as $j | if $j == " <> show (mod stopV 3) <> " then break $b else $i * 10 + $j end]]"
      2 -> "[label $a | range(3) as $i | label $b | range(4) as $j | if $i + $j == " <> show (mod stopV 4 + 1) <> " then break $a else [$i, $j] end]"
      3 -> "[limit(" <> limN <> "; range(" <> show (n1 + 4) <> "))]"
      4 -> "[limit(" <> show (n1 + 1) <> "; (1, 2, 3) | limit(" <> show n2 <> "; ., . + 10))]"
      5 -> "[first(range(" <> show n1 <> ")), last(range(" <> show (n1 + 1) <> ")), isempty(range(" <> show n1 <> "))]"
      6 -> "[nth(" <> nthN <> "; range(" <> show (n1 + 4) <> "))]"
      7 -> "[nth(0, " <> show (mod n2 3) <> "; 10, 20, 30, 40)]"
      8 -> "[range(" <> show rStart <> "; " <> show rEnd <> "; " <> show rStep <> ")]"
      _ -> "[label $x | foreach range(" <> show (n1 + 4) <> ") as $v (0; . + $v; if . >= " <> show (stopV * 2) <> " then break $x else . end)]"
  in
    Tuple { name: "fuzz_ctrl_" <> show idx, query, input: "null" } r8

-- | Family 5 (50 cases): Multi-arity def f(a; b), closures, recursion, shadowing
genFamily5Def :: Int -> Rng -> Tuple FuzzCase Rng
genFamily5Def idx r0 =
  let
    Tuple a r1 = randRange 1 6 r0
    Tuple b r2 = randRange 1 6 r1
    Tuple c r3 = randRange 1 5 r2
    Tuple k r4 = randRange 1 8 r3
    Tuple variant r5 = randInt 10 r4
    query = case variant of
      0 -> "def f(x; y): x + y * 2; " <> show k <> " | f(. + " <> show a <> "; . + " <> show b <> ")"
      1 -> "def f(g; $x): (g) + $x; [" <> show k <> " | f(. * 2; " <> show a <> ", " <> show b <> ")]"
      2 -> "def f: " <> show a <> "; def f(x): x + f; def f(x; y): f(x) + y; f(" <> show b <> "; " <> show c <> ")"
      3 -> "def acc($n; $s): if $n <= 0 then $s else acc($n - 1; $s + $n) end; acc(" <> show (a + 3) <> "; " <> show b <> ")"
      4 -> "def f(x; $x): x + $x; " <> show k <> " | f(. * 2; . + " <> show a <> ")"
      5 -> "def f($x; x): $x + x; " <> show k <> " | f(. + " <> show a <> "; . * 2)"
      6 -> "def apply2(g; h): g | h; " <> show k <> " | apply2(. + " <> show a <> "; . * " <> show b <> ")"
      7 -> show a <> " as $v | def addv($d): . + $v + $d; " <> show b <> " as $v | " <> show k <> " | addv(" <> show c <> ")"
      8 -> "def upd(p; fn): p |= fn; {\"x\":" <> show a <> ",\"y\":" <> show b <> "} | upd(.x; . + " <> show c <> ")"
      _ -> "def length: 999; def map(f): [\"shadow\"]; [{\"a\":" <> show a <> "} | .a |= . + 1, ([1,2] | length), \"\\(" <> show b <> ")\"]"
  in
    Tuple { name: "fuzz_def_" <> show idx, query, input: "null" } r5

-- | Family 6 (50 cases): transpose, combinations, while, until, indices/index/rindex
genFamily6Builtins :: Int -> Rng -> Tuple FuzzCase Rng
genFamily6Builtins idx r0 =
  let
    Tuple n r1 = randRange 0 3 r0
    Tuple lim r2 = randRange 3 9 r1
    Tuple step r3 = randRange 1 3 r2
    Tuple sHay r4 = randPick "ababa" [ "", "a", "aaaa", "ababa", "abcabc", "hello world", "mississippi" ] r3
    Tuple sNdl r5 = randPick "a" [ "", "a", "aa", "ab", "ba", "ss", "z" ] r4
    Tuple arrLen r6 = randRange 0 6 r5
    Tuple arrVal r7 = genSmallIntArr arrLen r6
    Tuple target r8 = randRange 0 3 r7
    Tuple variant r9 = randInt 10 r8
    Tuple inp query = case variant of
      0 ->
        let
          rows = JArr [ JArr [ JNum 1.0, JNum (Int.toNumber step) ], JArr [ JNum (Int.toNumber lim) ], if mod idx 2 == 0 then JNull else JArr [] ]
        in
          Tuple rows "transpose"
      1 ->
        let
          mat = if mod idx 3 == 0 then JArr [ JArr [ JNum 1.0, JNum 2.0 ], JArr [] ]
                else JArr [ JArr [ JNum 1.0, JNum 2.0 ], JArr [ JStr "a", JStr "b" ] ]
        in
          Tuple mat "[combinations]"
      2 -> Tuple (JArr [ JNum 0.0, JNum 1.0 ]) ("[combinations(" <> show n <> ")]")
      3 -> Tuple (JNum 0.0) ("[while(. < " <> show lim <> "; . + " <> show step <> ")]")
      4 -> Tuple (JNum 1.0) ("[while(. < " <> show (n + 4) <> "; . + 1, . + 2)]")
      5 -> Tuple (JNum 0.0) ("until(. >= " <> show lim <> "; . + " <> show step <> ")")
      6 -> Tuple (JStr sHay) ("[indices(\"" <> sNdl <> "\"), index(\"" <> sNdl <> "\"), rindex(\"" <> sNdl <> "\")]")
      7 -> Tuple arrVal ("[indices(" <> show target <> "), index(" <> show target <> "), rindex(" <> show target <> ")]")
      8 -> Tuple arrVal ("[indices([" <> show target <> ", " <> show (mod (target + 1) 3) <> "]), index([" <> show target <> "]), rindex([" <> show target <> "])]")
      _ -> Tuple JNull "[indices(1), index(1), rindex(1), indices(\"a\")]"
  in
    Tuple { name: "fuzz_bi_" <> show idx, query, input: stringifyJson inp } r9

genSmallIntArr :: Int -> Rng -> Tuple JValue Rng
genSmallIntArr len r0 =
  let
    res = tailRec go { rem: len, r: r0, acc: Nil }
  in
    Tuple (JArr (Array.fromFoldable (List.reverse res.acc))) res.r
  where
  go st
    | st.rem <= 0 = Done st
    | otherwise =
        let Tuple v r1 = randRange 0 3 st.r in
        Loop { rem: st.rem - 1, r: r1, acc: Cons (JNum (Int.toNumber v)) st.acc }

-- | Family 7 (50 cases): reduce, foreach, destructuring patterns (array, object, ?//)
genFamily7Fold :: Int -> Rng -> Tuple FuzzCase Rng
genFamily7Fold idx r0 =
  let
    Tuple arr r1 = genSmallIntArr (mod idx 5 + 1) r0
    Tuple initV r2 = randRange (-3) 5 r1
    Tuple skipV r3 = randRange 0 3 r2
    Tuple doc r4 = genStructuredDoc r3
    Tuple variant r5 = randInt 8 r4
    Tuple inp query = case variant of
      0 -> Tuple arr ("reduce .[] as $x (" <> show initV <> "; . + $x)")
      1 -> Tuple arr ("reduce .[] as $x (" <> show initV <> "; if $x == " <> show skipV <> " then empty else . + $x end)")
      2 -> Tuple arr ("[foreach .[] as $x (" <> show initV <> "; . + $x)]")
      3 -> Tuple arr ("[foreach .[] as $x (" <> show initV <> "; . + $x; [., $x])]")
      4 -> Tuple arr ("[foreach .[] as $x (" <> show initV <> "; if $x == " <> show skipV <> " then empty else . + $x end; .)]")
      5 -> Tuple (JArr [ JArr [ JNum 1.0, JNum 10.0 ], JArr [ JNum 2.0, JNum 20.0 ], JArr [ JNum 3.0, JNum 30.0 ] ])
             ("reduce .[] as [$a, $b] (0; . + $a * $b)")
      6 -> Tuple doc ("try (. as {a: [$x, $y], n: $n} ?// [$x, $y] | [$x, $y]) catch \"ERR\"")
      _ -> Tuple arr ("reduce (foreach .[] as $a (0; . + $a)) as $x (" <> show initV <> "; . + $x)")
  in
    Tuple { name: "fuzz_fold_" <> show idx, query, input: stringifyJson inp } r5

-- | Family 8 (50 cases): Arithmetic, comparisons, booleans, if/elif/else, //, try/catch, ?
genFamily8Expr :: Int -> Rng -> Tuple FuzzCase Rng
genFamily8Expr idx r0 =
  let
    Tuple a r1 = randRange (-8) 8 r0
    Tuple b r2 = randRange (-5) 5 r1
    Tuple c r3 = randRange 1 5 r2
    Tuple doc r4 = genStructuredDoc r3
    Tuple v1 r5 = genJValue 1 r4
    Tuple v2 r6 = genJValue 1 r5
    Tuple variant r7 = randInt 10 r6
    Tuple inp query = case variant of
      0 -> Tuple JNull ("(" <> show a <> " + " <> show b <> ") * " <> show c <> " - (" <> show a <> " % " <> show c <> ")")
      1 -> Tuple JNull ("try (" <> show a <> " / " <> show b <> ") catch \"DIV0\"")
      2 -> Tuple (JArr [ v1, v2 ]) ("[.[0] == .[1], .[0] != .[1], .[0] < .[1], .[0] <= .[1], .[0] > .[1], .[0] >= .[1]]")
      3 -> Tuple (JArr [ v1, v2 ]) ("[(.[0] and .[1]), (.[0] or .[1]), (.[0] | not), (.[0] // .[1])]")
      4 -> Tuple (JNum (Int.toNumber a)) ("if . < -2 then \"lo\" elif . == 0 then \"zero\" elif . > 2 then \"hi\" else \"mid\" end")
      5 -> Tuple doc ("[(.a? | length?), (.b? | keys?), (.n? // 0), (try (.s / \",\") catch [])]")
      6 -> Tuple JNull ("\"ab\" * " <> show (mod (idx + 3) 6 - 1))
      7 -> Tuple (JArr [ JObj [ Tuple "a" (JObj [ Tuple "x" (JNum (Int.toNumber a)) ]), Tuple "b" (JNum 1.0) ], JObj [ Tuple "a" (JObj [ Tuple "y" (JNum (Int.toNumber b)) ]), Tuple "c" (JNum 2.0) ] ]) (".[0] * .[1]")
      8 -> Tuple (JArr [ JArr [ JNum 1.0, JNum 2.0, JNum 3.0, JNum 2.0 ], JArr [ JNum (Int.toNumber (mod c 3 + 1)) ] ]) (".[0] - .[1]")
      _ -> Tuple JNull ("[(" <> show a <> ", " <> show b <> ") + (10, 20)]")
  in
    Tuple { name: "fuzz_expr_" <> show idx, query, input: stringifyJson inp } r7

-- | Family 9 (50 cases): Sorting, grouping, aggregation, collections, entries, contains, bsearch
genFamily9Coll :: Int -> Rng -> Tuple FuzzCase Rng
genFamily9Coll idx r0 =
  let
    Tuple recs r1 = genRecordArray r0
    Tuple mixed r2 = genJArray 1 6 r1
    Tuple k r3 = randPick "v" [ "cat", "v", "w", "ok" ] r2
    Tuple depth r4 = randRange 0 3 r3
    Tuple variant r5 = randInt 10 r4
    Tuple inp query = case variant of
      0 -> Tuple recs ("sort_by(." <> k <> ") | map(." <> k <> ")")
      1 -> Tuple recs ("group_by(.cat) | map({cat: .[0].cat, n: length, s: (map(.v) | add)})")
      2 -> Tuple recs ("unique_by(.cat) | [length, (min_by(.v).v?), (max_by(.v).v?)]")
      3 -> Tuple mixed ("[sort, unique, reverse, min, max]")
      4 -> Tuple (JArr [ mixed, JArr [ mixed ] ]) ("flatten(" <> show depth <> ") | length")
      5 -> Tuple recs ("[any(.ok), all(.ok), any(.[]; .v > 5), all(.[]; .v > -10)]")
      6 -> Tuple recs ("map(to_entries | from_entries) | map(with_entries(.key |= \"p_\" + .))")
      7 -> Tuple (JArr [ JNum 1.0, JNum 3.0, JNum 5.0, JNum 7.0, JNum 9.0 ]) ("bsearch(" <> show (mod idx 11) <> ")")
      8 -> Tuple recs ("map(select(.ok) | has(\"v\")) | [., (map(select(.)) | length)]")
      _ -> Tuple (JObj [ Tuple "a" (JArr [ JNum 1.0, JNum 2.0, JNum 3.0 ]), Tuple "b" (JStr "hello") ])
             ("[contains({\"a\":[2]}), contains({\"a\":[9]}), ({\"a\":[1]} | inside(.))]")
  in
    Tuple { name: "fuzz_coll_" <> show idx, query, input: stringifyJson inp } r5

-- | Family 10 (50 cases): Strings, Unicode, interpolation, @formats, JSON/number/math builtins
genFamily10StrFmt :: Int -> Rng -> Tuple FuzzCase Rng
genFamily10StrFmt idx r0 =
  let
    Tuple sAscii r1 = randPick "hello" asciiStrPool r0
    Tuple sUni r2 = randPick "café" unicodeStrPool r1
    Tuple num r3 = randPick 1.5 binExactNums r2
    Tuple variant r4 = randInt 10 r3
    Tuple inp query = case variant of
      0 -> Tuple (JStr sUni) "[length, utf8bytelength, (explode | implode == .)]"
      1 -> Tuple (JStr sAscii) "[ascii_downcase, ascii_upcase, startswith(\"a\"), endswith(\"z\"), ltrimstr(\"pre_\"), rtrimstr(\"_suf\")]"
      2 -> Tuple (JStr sAscii) "split(\",\") | join(\"|\")"
      3 -> Tuple (JStr sUni) "@base64 | [., @base64d]"
      4 -> Tuple (JStr sUni) "[@text, @json, @html, @uri, @sh]"
      5 -> Tuple (JArr [ JStr sAscii, JNum num, JNull, JBool (mod idx 2 == 0) ]) "[@csv, @tsv, @sh]"
      6 -> Tuple (JObj [ Tuple "k" (JStr sAscii), Tuple "n" (JNum num) ]) "\"k=\\(.k)|n=\\(.n + 1)\""
      7 -> Tuple (JObj [ Tuple "a" (JNum num), Tuple "s" (JStr sUni) ]) "tojson | fromjson == ."
      8 -> Tuple (JNum num) "[floor, ceil, round, trunc, abs, fabs]"
      _ -> Tuple (JStr (show (mod idx 20 - 10))) "tonumber | [., tostring]"
  in
    Tuple { name: "fuzz_strfmt_" <> show idx, query, input: stringifyJson inp } r4

-- | Family 11 (50 cases): Recursive tree traversals (walk, recurse, .., paths)
genFamily11Tree :: Int -> Rng -> Tuple FuzzCase Rng
genFamily11Tree idx r0 =
  let
    Tuple tree r1 = genTree 3 r0
    Tuple delta r2 = randRange 1 5 r1
    Tuple thresh r3 = randRange (-2) 6 r2
    Tuple variant r4 = randInt 8 r3
    query = case variant of
      0 -> "walk(if type == \"number\" then . + " <> show delta <> " else . end)"
      1 -> "walk(if type == \"number\" and . < " <> show thresh <> " then empty else . end)"
      2 -> "walk(if type == \"object\" then with_entries(.key |= ascii_upcase) else . end)"
      3 -> "[.. | numbers] | [length, (add // 0)]"
      4 -> "[.. | scalars] | length"
      5 -> "[paths(numbers)]"
      6 -> "[recurse(.next? | values) | .v?]"
      _ -> "[path(..)] | length"
  in
    Tuple { name: "fuzz_tree_" <> show idx, query, input: stringifyJson tree } r4

-- | Family 12 (50 cases): Compound multi-stage pipelines + error parity fuzzing
genFamily12Compound :: Int -> Rng -> Tuple FuzzCase Rng
genFamily12Compound idx r0 =
  let
    Tuple recs r1 = genRecordArray r0
    Tuple doc r2 = genStructuredDoc r1
    Tuple k r3 = randRange 1 4 r2
    Tuple variant r4 = randInt 10 r3
    Tuple inp query = case variant of
      0 -> Tuple recs ("def score($mul; bonus): (.v * $mul) + bonus; [.[] | select(.ok) | {cat, s: score(" <> show k <> "; .w)}] | group_by(.cat) | map({cat: .[0].cat, tot: (map(.s) | add)})")
      1 -> Tuple recs ("[label $stop | .[] | if .v < 0 then break $stop else .cat end] | unique")
      2 -> Tuple recs ("(.[] | select(.ok | not)) |= empty | map(.tags |= map(ascii_upcase)) | transpose")
      3 -> Tuple doc ("def norm(p): p |= if type == \"number\" then abs else . end; norm(.n) | pick(.n, .s, .ok)")
      4 -> Tuple recs ("[limit(" <> show k <> "; .[] | .tags[])] | indices(\"a\")")
      5 -> Tuple recs ("def qsort: if length <= 1 then . else .[0] as $p | .[1:] | ([.[] | select(. < $p)] | qsort) + [$p] + ([.[] | select(. >= $p)] | qsort) end; map(.v) | qsort")
      6 -> Tuple doc ("reduce (paths(numbers)) as $p (.; setpath($p; getpath($p) * 2))")
      7 -> Tuple (JArr [ JNum 1.0, JNum 2.0 ]) ("setpath([\"bad\"]; 1)") -- intentional error parity check
      8 -> Tuple doc ("path(.n + 1)") -- intentional invalid path error parity check
      _ -> Tuple JNull ("nth(-1; 1, 2, 3)") -- intentional negative nth error parity check
  in
    Tuple { name: "fuzz_pipe_" <> show idx, query, input: stringifyJson inp } r4

-- | Generates 600 deterministic randomized fuzz cases (50 per family across 12 families).
fuzzCases :: Array FuzzCase
fuzzCases =
  let
    st0 = { r: Rng 42421, acc: Nil }
    st1 = runFamily 50 genFamily1Path st0
    st2 = runFamily 50 genFamily2SetDel st1
    st3 = runFamily 50 genFamily3Update st2
    st4 = runFamily 50 genFamily4Ctrl st3
    st5 = runFamily 50 genFamily5Def st4
    st6 = runFamily 50 genFamily6Builtins st5
    st7 = runFamily 50 genFamily7Fold st6
    st8 = runFamily 50 genFamily8Expr st7
    st9 = runFamily 50 genFamily9Coll st8
    st10 = runFamily 50 genFamily10StrFmt st9
    st11 = runFamily 50 genFamily11Tree st10
    st12 = runFamily 50 genFamily12Compound st11
  in
    Array.fromFoldable (List.reverse st12.acc)
  where
  runFamily count genFn stStart =
    tailRec go { i: 0, r: stStart.r, acc: stStart.acc }
    where
    go st
      | st.i >= count = Done { r: st.r, acc: st.acc }
      | otherwise =
          let Tuple fc r' = genFn st.i st.r in
          Loop { i: st.i + 1, r: r', acc: Cons fc st.acc }
