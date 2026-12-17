module

import all Unfurl.SExpr

public import Tests.Infra

namespace LexerTest

open SExpr

abbrev Input :=
  String

instance : ToString Input where
  toString s := s

abbrev Output :=
  Except LexError Token

deriving instance BEq, ToString for Output

abbrev Case :=
  TestSuite.Case Input Output

abbrev Outcome :=
  TestSuite.Outcome

def formatSuccess (case_name : String) : String :=
  s!"{case_name} OK"

def formatFailure (case : Case) (actual : Output) : String :=
  s!"{case.name}\n" ++ s!"for input\n\t{case.input}\n" ++ s!"expected\n\t{case.expected}\n" ++
    s!"was\n\t{actual}\n"

def run (input : Input) : Output :=
  nextToken input |> Except.map Prod.fst

def report (case : Case) (actual : Output) : String :=
  if case.expected == actual then formatSuccess case.name else formatFailure case actual

def Checker :=
  TestSuite.Checker Input Output

def checker : Checker :=
  ⟨run, report⟩

def cases : List Case :=
  [
    ⟨"LParen no whitespace", "(", pure .lParen⟩,
    ⟨"RParen no whitespace", ")", pure .rParen⟩,
    ⟨"LParen leading whitespace", "   \t\t\t\n\n\n\n(", pure .lParen⟩,
    ⟨"RParen leading whitespace", "\r\r\r\t\t\t\n\n\n\n)", pure .rParen⟩,
  ]

def TestSuite :=
  TestSuite.TestSuite Input Output

def suite : TestSuite :=
  ⟨checker, cases⟩

end LexerTest
