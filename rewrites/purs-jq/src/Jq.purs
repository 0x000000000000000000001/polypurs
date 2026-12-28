module Jq
  ( compile
  , evalValue
  , run
  , runStream
  ) where

import Prelude

import Control.Monad.Rec.Class (Step(..), tailRec)
import Data.Array as Array
import Data.Either (Either(..))
import Data.List (List(..))
import Data.List as List
import Data.Maybe (Maybe(..))
import Jq.Bytecode (Program)
import Jq.Compiler (compileExpr)
import Jq.Json (JValue, parseJson, parseJsonStream, stringifyJson)
import Jq.Parser (parseQuery)
import Jq.VM (runProgram)

compile :: String -> Either String Program
compile queryStr = do
  ast <- parseQuery queryStr
  compileExpr ast

evalValue :: String -> JValue -> Either String (Array JValue)
evalValue queryStr val = do
  prog <- compile queryStr
  runProgram prog val

run :: String -> String -> Either String (Array String)
run queryStr jsonInput = do
  prog <- compile queryStr
  val <- parseJson jsonInput
  outs <- runProgram prog val
  Right (map stringifyJson outs)

runStream :: String -> String -> Either String (Array String)
runStream queryStr jsonInput = do
  prog <- compile queryStr
  vals <- parseJsonStream jsonInput
  tailRec (go prog vals (Array.length vals)) { i: 0, acc: Nil }
  where
  go prog vals len st
    | st.i >= len = Done (Right (Array.concat (Array.fromFoldable (List.reverse st.acc))))
    | otherwise = case Array.index vals st.i of
        Nothing -> Done (Right (Array.concat (Array.fromFoldable (List.reverse st.acc))))
        Just v -> case runProgram prog v of
          Left err -> Done (Left err)
          Right res -> Loop { i: st.i + 1, acc: Cons (map stringifyJson res) st.acc }
