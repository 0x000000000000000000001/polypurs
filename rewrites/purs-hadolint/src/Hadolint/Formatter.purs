module Hadolint.Formatter
  ( formatCheckTTY
  , formatChecksTTY
  , formatChecksJson
  ) where

import Prelude

import Data.Char (toCharCode)
import Data.String as String
import Data.String.CodeUnits as CU
import Hadolint.Rule (CheckFailure, severityText)

formatCheckTTY :: String -> CheckFailure -> String
formatCheckTTY fileName f =
  fileName <> ":" <> show f.line <> " " <> f.code <> " " <> severityText f.severity <> ": " <> f.message

formatChecksTTY :: String -> Array CheckFailure -> Array String
formatChecksTTY fileName checks = map (formatCheckTTY fileName) checks

formatChecksJson :: String -> Array CheckFailure -> String
formatChecksJson fileName checks =
  "[" <> String.joinWith "," (map formatOne checks) <> "]"
  where
  formatOne f =
    "{\"code\":" <> jsonString f.code
      <> ",\"column\":1"
      <> ",\"file\":" <> jsonString fileName
      <> ",\"level\":" <> jsonString (severityText f.severity)
      <> ",\"line\":" <> show f.line
      <> ",\"message\":" <> jsonString f.message
      <> "}"

jsonString :: String -> String
jsonString s =
  "\"" <> String.joinWith "" (map escChar (CU.toCharArray s)) <> "\""
  where
  escChar c = case c of
    '"' -> "\\\""
    '\\' -> "\\\\"
    '\n' -> "\\n"
    '\r' -> "\\r"
    '\t' -> "\\t"
    _ ->
      if toCharCode c < 0x20 then " "
      else CU.singleton c
