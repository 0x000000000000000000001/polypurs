module Prettier.Json.Printer
  ( jsonToDoc
  , formatJson
  , formatJsonWith
  ) where

import Prelude hiding (join)

import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as Array
import Data.Array.ST as STArray
import Data.Either (Either)
import Data.Maybe (Maybe(..))
import Prettier.Doc (Doc, PrintOptions, concat, defaultOptions, empty, fill, group, groupWith, hardline, indent, join, line, printDocToString, softline, text)
import Prettier.Json.Ast (JsonValue(..))
import Prettier.Json.Parser (parseJson)

data JsonDocFrame
  = JDEnter JsonValue
  | JDBuildMember String
  | JDBuildObject Boolean Int
  | JDBuildArray Boolean Int

-- | Format a JSON string using default Prettier options (`printWidth: 80`).
formatJson :: String -> Either String String
formatJson = formatJsonWith defaultOptions

-- | Format a JSON string using explicit `PrintOptions`.
formatJsonWith :: PrintOptions -> String -> Either String String
formatJsonWith opts src = map (\v -> printDocToString opts (concat [ jsonToDoc v, hardline ])) (parseJson src)

-- | Iterative conversion of a parsed `JsonValue` into a Prettier-faithful `Doc`.
-- |
-- | Uses explicit `STArray` stacks so deeply nested JSON (500+ levels) never
-- | overflows the host call stack on JS, Go, Rust, PHP, or Python (`pypurs`).
-- |
-- | Mirrors Prettier 3.9.4 JSON rules:
-- |   - Empty arrays `[]` and objects `{}`.
-- |   - Objects use bracket spacing (`{ "a": 1 }`) when flat and 1-property-per-line
-- |     when broken; multiline objects (newline between `{` and first key) preserve
-- |     broken layout (`shouldBreak: true`).
-- |   - Pure-numeric arrays with >= 2 elements use `Fill` (`conciseArray`).
-- |   - Multi-element arrays whose elements are all multi-element arrays or all
-- |     multi-property objects force a break (`shouldBreak: true`).
jsonToDoc :: JsonValue -> Doc
jsonToDoc rootVal = ST.run do
  work <- STArray.new
  vals <- STArray.new
  void $ STArray.push (JDEnter rootVal) work
  ST.while
    ( do
        len <- STArray.length work
        pure (len > 0)
    )
    do
      mFrame <- STArray.pop work
      case mFrame of
        Nothing -> pure unit
        Just (JDEnter val) -> case val of
          JNull -> void $ STArray.push (text "null") vals
          JBool true -> void $ STArray.push (text "true") vals
          JBool false -> void $ STArray.push (text "false") vals
          JNumber s -> void $ STArray.push (text s) vals
          JString s -> void $ STArray.push (text s) vals
          JArray elems -> do
            let n = Array.length elems
            if n == 0 then
              void $ STArray.push (text "[]") vals
            else if n > 1 && isAllNumbers elems then
              void $ STArray.push (printConciseNumericArray elems) vals
            else do
              let shouldBreak = n > 1 && (allMultiArrays elems || allMultiObjects elems)
              void $ STArray.push (JDBuildArray shouldBreak n) work
              iRef <- STRef.new (n - 1)
              ST.while
                ( do
                    i <- STRef.read iRef
                    pure (i >= 0)
                )
                do
                  i <- STRef.read iRef
                  case Array.index elems i of
                    Just el -> void $ STArray.push (JDEnter el) work
                    Nothing -> pure unit
                  _ <- STRef.write (i - 1) iRef
                  pure unit
          JObject multiline members -> do
            let n = Array.length members
            if n == 0 then
              void $ STArray.push (text "{}") vals
            else do
              void $ STArray.push (JDBuildObject multiline n) work
              iRef <- STRef.new (n - 1)
              ST.while
                ( do
                    i <- STRef.read iRef
                    pure (i >= 0)
                )
                do
                  i <- STRef.read iRef
                  case Array.index members i of
                    Just m -> do
                      void $ STArray.push (JDBuildMember m.key) work
                      void $ STArray.push (JDEnter m.value) work
                    Nothing -> pure unit
                  _ <- STRef.write (i - 1) iRef
                  pure unit
        Just (JDBuildMember key) -> do
          mValDoc <- STArray.pop vals
          case mValDoc of
            Just valDoc ->
              void $ STArray.push (group (concat [ text key, text ": ", valDoc ])) vals
            Nothing -> pure unit
        Just (JDBuildObject multiline n) -> do
          propDocs <- popNDocs n vals
          let sep = concat [ text ",", line ]
          let
            objDoc = groupWith { id: Nothing, shouldBreak: multiline } $ concat
              [ text "{"
              , indent (concat [ line, join sep propDocs ])
              , line
              , text "}"
              ]
          void $ STArray.push objDoc vals
        Just (JDBuildArray shouldBreak n) -> do
          elemDocs <- popNDocs n vals
          let sep = concat [ text ",", line ]
          let
            arrDoc = groupWith { id: Nothing, shouldBreak } $ concat
              [ text "["
              , indent (concat [ softline, join sep elemDocs ])
              , softline
              , text "]"
              ]
          void $ STArray.push arrDoc vals
  mFinal <- STArray.pop vals
  pure case mFinal of
    Just d -> d
    Nothing -> empty

popNDocs :: forall h. Int -> STArray.STArray h Doc -> ST.ST h (Array Doc)
popNDocs n vals = do
  rev <- STArray.new
  ST.for 0 n \_ -> do
    mItem <- STArray.pop vals
    case mItem of
      Just d -> void $ STArray.push d rev
      Nothing -> pure unit
  out <- STArray.new
  len <- STArray.length rev
  iRef <- STRef.new (len - 1)
  ST.while
    ( do
        i <- STRef.read iRef
        pure (i >= 0)
    )
    do
      i <- STRef.read iRef
      mD <- STArray.peek i rev
      case mD of
        Just d -> void $ STArray.push d out
        Nothing -> pure unit
      _ <- STRef.write (i - 1) iRef
      pure unit
  STArray.unsafeFreeze out

printConciseNumericArray :: Array JsonValue -> Doc
printConciseNumericArray elems =
  let
    n = Array.length elems
    parts = ST.run do
      out <- STArray.new
      ST.for 0 n \i -> do
        case Array.index elems i of
          Just (JNumber s) -> do
            let itemDoc = text s
            if i < n - 1 then do
              void $ STArray.push (concat [ itemDoc, text "," ]) out
              void $ STArray.push line out
            else
              void $ STArray.push itemDoc out
          _ -> pure unit
      STArray.unsafeFreeze out
  in
    group $ concat
      [ text "["
      , indent (concat [ softline, fill parts ])
      , softline
      , text "]"
      ]

isAllNumbers :: Array JsonValue -> Boolean
isAllNumbers = Array.all isNum
  where
  isNum (JNumber _) = true
  isNum _ = false

allMultiArrays :: Array JsonValue -> Boolean
allMultiArrays = Array.all isMultiArr
  where
  isMultiArr (JArray xs) = Array.length xs > 1
  isMultiArr _ = false

allMultiObjects :: Array JsonValue -> Boolean
allMultiObjects = Array.all isMultiObj
  where
  isMultiObj (JObject _ ms) = Array.length ms > 1
  isMultiObj _ = false
