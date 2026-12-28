module Ajv
  ( compile
  , compileJson
  , compileBatch
  , validateJsonString
  , module Ajv.Json
  , module Ajv.Schema
  , module Ajv.Tape
  , module Ajv.Validate
  ) where

import Ajv.Compiler (compileSchema, compileSchemaBatch, compileSchemaJson)
import Ajv.Json (JValue(..), jObject, jString, jsonEq, parseJson, parseJsonBytes, stringifyJson)
import Ajv.Schema (CompiledBatch(..), CompiledSchema(..), ValidationError)
import Ajv.Tape (DocBatch(..), JDoc(..), fromJDoc, toDocBatch, toJDoc, validateBatchBits, validateDoc)
import Ajv.Validate (validate, validateErrors)
import Data.Either (Either(..))

compile :: String -> Either String CompiledSchema
compile = compileSchema

compileJson :: JValue -> Either String CompiledSchema
compileJson = compileSchemaJson

compileBatch :: Array JValue -> Either String CompiledBatch
compileBatch = compileSchemaBatch

validateJsonString :: CompiledSchema -> String -> Either String Boolean
validateJsonString schema src =
  case parseJson src of
    Left err -> Left err
    Right jv -> Right (validate schema jv)
