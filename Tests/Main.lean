module

import all Tests.Infra
import all Tests.Lexer

open LexerTest in
def lexerRunSuite : IO UInt32 := do
  let suite := suite
  let outcomes := TestSuite.checkSuite suite
  let summary ← TestSuite.present outcomes
  let () ← IO.println s!"Lexer tests: {summary.passed}/{summary.total}"
  let exit := if summary.total == summary.passed then 0 else 1
  pure exit

public def main : IO UInt32 := do
  lexerRunSuite
