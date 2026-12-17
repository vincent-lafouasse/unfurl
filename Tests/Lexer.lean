module

import all Unfurl.SExpr

public import Tests.Infra

namespace LexerTest

open SExpr

protected abbrev Input :=
  String

instance : ToString LexerTest.Input where
  toString s := s

protected abbrev Output :=
  Except LexError Token

deriving instance BEq, ToString for LexerTest.Output

protected abbrev Case :=
  TestSuite.Case LexerTest.Input LexerTest.Output

protected abbrev Outcome :=
  TestSuite.Outcome

def formatSuccess (case_name : String) : String :=
  s!"{case_name} OK"

def formatFailure (case : LexerTest.Case) (actual : LexerTest.Output) : String :=
  s!"{case.name}\n" ++ s!"for input\n\t{case.input}\n" ++ s!"expected\n\t{case.expected}\n" ++
    s!"was\n\t{actual}\n"

protected def run (input : LexerTest.Input) : LexerTest.Output :=
  nextToken input |> Except.map Prod.fst

protected def report (case : LexerTest.Case) (actual : LexerTest.Output) : String :=
  if case.expected == actual then formatSuccess case.name else formatFailure case actual

protected def Checker : TestSuite.Checker LexerTest.Input LexerTest.Output where
  run := run
  report := report

protected def checker : TestSuite.Checker LexerTest.Input LexerTest.Output :=
  ⟨LexerTest.run, LexerTest.report⟩

protected def cases : List LexerTest.Case :=
  [
    ⟨"LParen no whitespace", "(", pure .lParen⟩,
    ⟨"RParen no whitespace", ")", pure .rParen⟩,
    ⟨"LParen leading whitespace", "   \t\t\t\n\n\n\n(", pure .lParen⟩,
    ⟨"RParen leading whitespace", "\r\r\r\t\t\t\n\n\n\n)", pure .rParen⟩,
  ]

protected def suite : TestSuite.TestSuite LexerTest.Input LexerTest.Output :=
  ⟨LexerTest.checker, LexerTest.cases⟩

end LexerTest
