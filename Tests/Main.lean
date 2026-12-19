module

import all Tests.Infra.TestSuite
import all Tests.Lexer
import all Tests.ByteSlice

open TestSuite in
def lexerRunSuite : IO UInt32 := do
  let suite := LexerTest.suite
  let outcomes := checkSuite suite
  let summary ← present outcomes
  let () ← IO.println s!"Lexer tests: {summary.passed}/{summary.total}"
  let exit := if summary.ok then 0 else 1
  pure exit

def byteSliceRun : IO UInt32 := do
  let failures := ByteSliceTest.testByteSliceFailures
  if failures.isEmpty then pure 0
  else
    let () ← IO.println s!"ByteSlice failures: {failures}"
    pure 1

public def main : IO UInt32 := do
  let byteSlice ← byteSliceRun
  if byteSlice != 0 then return byteSlice
  lexerRunSuite
