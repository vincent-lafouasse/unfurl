module

import all Tests.Infra.TestSuite
import all Tests.Lexer

open TestSuite in
def lexerRunSuite : IO UInt32 := do
  let suite := LexerTest.suite
  let outcomes := checkSuite suite
  let summary ← present outcomes
  let () ← IO.println s!"Lexer tests: {summary.passed}/{summary.total}"
  let exit := if summary.ok then 0 else 1
  pure exit

public def main : IO UInt32 := do
  lexerRunSuite
