module

import all Tests.Lexer

public def main : IO UInt32 := do
  let ok ← SExpr.runLexerTests
  return if ok then 0 else 1
