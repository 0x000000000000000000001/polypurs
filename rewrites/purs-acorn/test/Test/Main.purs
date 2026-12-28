module Test.Main where

import Prelude

import Acorn (computeAstDigest, formatParseError, parseModule)
import Data.Either (Either(..))
import Effect (Effect)
import Effect.Console as Console
import Node.Process as Process

main :: Effect Unit
main = do
  let src = "import { a as b } from './m.js';\nexport const f = async (x, { y = 1, ...r }) => await x?.fn(y, r);\n"
  case parseModule src of
    Left err -> do
      Console.error ("FAIL: " <> formatParseError err)
      Process.exit' 1
    Right arena -> do
      let d = computeAstDigest arena
      Console.log ("TEST OK nodes=" <> show d.nodes <> " digest=" <> show d.digest)
