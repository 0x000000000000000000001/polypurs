module Test.Main where

import Prelude

import Black (format, formatWith)
import Data.Either (Either(..))
import Effect (Effect)
import Effect.Console as Console
import Node.Process as Process

assertFmt :: String -> String -> String -> Effect Boolean
assertFmt name input expected =
  case format input of
    Left err -> do
      Console.error ("FAIL [" <> name <> "]: error " <> err)
      pure false
    Right actual ->
      if actual == expected then do
        Console.log ("PASS [" <> name <> "]")
        pure true
      else do
        Console.error ("FAIL [" <> name <> "]:\n  expected: " <> show expected <> "\n  actual  : " <> show actual)
        pure false

main :: Effect Unit
main = do
  r1 <- assertFmt "quotes"
    "a = 'hello'\nb = 'has \"double\"'\n"
    "a = \"hello\"\nb = 'has \"double\"'\n"
  r2 <- assertFmt "blank_lines"
    "import os\nx=1\ndef f(a=1,b:int=2)->int:\n    return a+b\n"
    "import os\n\nx = 1\n\n\ndef f(a=1, b: int = 2) -> int:\n    return a + b\n"
  r3 <- assertFmt "magic_comma"
    "x = [1, 2, 3,]\n"
    "x = [\n    1,\n    2,\n    3,\n]\n"
  r4 <- assertFmt "long_binop"
    "total = first_very_long_variable + second_very_long_variable + third_very_long_variable + fourth_very_long_variable\n"
    "total = (\n    first_very_long_variable\n    + second_very_long_variable\n    + third_very_long_variable\n    + fourth_very_long_variable\n)\n"
  r5 <- assertFmt "slices_power"
    "a = x[1:2]\nb = x[1+1:2]\nc = 2 ** 3\nd = -x ** 2\n"
    "a = x[1:2]\nb = x[1 + 1 : 2]\nc = 2**3\nd = -(x**2)\n"
  r6 <- assertFmt "comments"
    "#no space\nx=1#inline\n"
    "# no space\nx = 1  # inline\n"
  r7 <- case formatWith { lineLength: 40 } "result = call_func(alpha_one, beta_two, gamma_three)\n" of
    Right out | out == "result = call_func(\n    alpha_one, beta_two, gamma_three\n)\n" -> do
      Console.log "PASS [custom_line_length]"
      pure true
    Right out -> do
      Console.error ("FAIL [custom_line_length]: got " <> show out)
      pure false
    Left err -> do
      Console.error ("FAIL [custom_line_length]: " <> err)
      pure false
  let allOk = r1 && r2 && r3 && r4 && r5 && r6 && r7
  if allOk then
    Console.log "All 7 unit smoke tests passed."
  else
    Process.exit' 1
