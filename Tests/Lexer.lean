module

import all Unfurl.SExpr

public import Tests.Infra.Instances
public import Tests.Infra.TestSuite

namespace LexerTest

open SExpr

abbrev Input :=
  String

abbrev Output :=
  Except LexError Token

abbrev Case :=
  TestSuite.Case Input Output

def formatSuccess (caseName : String) : String :=
  s!"{caseName} OK"

def formatFailure (case : Case) (actual : Output) : String :=
  s!"{case.name}\n" ++ s!"for input\n\t{case.input}\n" ++ s!"expected\n\t{case.expected}\n" ++
    s!"was\n\t{actual}\n"

def run (input : Input) : Output :=
  nextToken input |> Except.map Prod.fst

def report (case : Case) (actual : Output) : String :=
  if case.expected == actual then formatSuccess case.name else formatFailure case actual

abbrev Checker :=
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

abbrev TestSuite :=
  TestSuite.TestSuite Input Output

def suite : TestSuite :=
  ⟨checker, cases⟩

end LexerTest
