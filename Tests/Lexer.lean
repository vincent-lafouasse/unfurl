module

import all Unfurl.SExpr

public import Tests.Infra.Instances
public import Tests.Infra.TestSuite

namespace LexerTest

namespace Lexer

end Lexer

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
    ⟨"Identifier no whitespace", "abc", pure (.identifier "abc".toSlice)⟩,
    ⟨"Identifier leading whitespace", "  \t\n abc", pure (.identifier "abc".toSlice)⟩,
    ⟨"Identifier single letter", "x", pure (.identifier "x".toSlice)⟩,
    ⟨"Identifier with digits", "abc123", pure (.identifier "abc123".toSlice)⟩,
    ⟨"Identifier mixed case", "fooBar", pure (.identifier "fooBar".toSlice)⟩,
    ⟨"String no whitespace", "\"hello\"", pure (.string "hello".toSlice)⟩,
    ⟨"String leading whitespace", "  \t\n \"hello\"", pure (.string "hello".toSlice)⟩,
    ⟨"String empty", "\"\"", pure (.string "".toSlice)⟩,
    ⟨"String with spaces", "\"a b c\"", pure (.string "a b c".toSlice)⟩,
    ⟨"Integer no whitespace", "123", pure (.integer 123)⟩,
    ⟨"Integer leading whitespace", "  \t\n 123", pure (.integer 123)⟩,
    ⟨"Integer zero", "0", pure (.integer 0)⟩,
    ⟨"Integer negative", "-42", pure (.integer (-42))⟩,
    ⟨"Integer negative leading whitespace", "  \t\n -42", pure (.integer (-42))⟩,
    ⟨"Eof empty input", "", pure .eof⟩,
    ⟨"Eof whitespace only", "  \t\n ", pure .eof⟩,
    ⟨"Error NUL", "\x00", .error (.unrecognizedChar '\x00')⟩,
    ⟨"Error SOH", "\x01", .error (.unrecognizedChar '\x01')⟩,
    ⟨"Error BEL", "\x07", .error (.unrecognizedChar '\x07')⟩,
    ⟨"Error vertical tab", "\x0b", .error (.unrecognizedChar '\x0b')⟩,
    ⟨"Error form feed", "\x0c", .error (.unrecognizedChar '\x0c')⟩,
    ⟨"Error ESC", "\x1b", .error (.unrecognizedChar '\x1b')⟩,
    ⟨"Error DEL", "\x7f", .error (.unrecognizedChar '\x7f')⟩,
    ⟨"Error control char leading whitespace", "  \t\n \x01", .error (.unrecognizedChar '\x01')⟩,
    ⟨"Error control char before valid token", "\x01(", .error (.unrecognizedChar '\x01')⟩,
    ⟨"Comment before token", "; comment\n(", pure .lParen⟩,
    ⟨"Comment only", "; only a comment", pure .eof⟩,
    ⟨"Comment only with newline", "; only a comment\n", pure .eof⟩,
    ⟨"Several comment lines", "; a\n; b\n  abc", pure (.identifier "abc".toSlice)⟩,
    ⟨"Comment ends identifier", "abc; comment", pure (.identifier "abc".toSlice)⟩,
    ⟨"Comment ends integer", "123; comment", pure (.integer 123)⟩,
    ⟨"Error non-ASCII", "é", .error (.unrecognizedChar 'é')⟩,
    ⟨"Error stray hash", "#", .error (.unrecognizedChar '#')⟩,
    ⟨"Error stray at sign", "@", .error (.unrecognizedChar '@')⟩,
    ⟨"Error digits then letters", "123abc", .error (.malformedAtom "123abc".toSlice)⟩,
    ⟨"Error digits then letters leading whitespace", "  \t\n 123abc",
      .error (.malformedAtom "123abc".toSlice)⟩,
    ⟨"Error leading zero", "0123", .error (.malformedAtom "0123".toSlice)⟩,
    ⟨"Error lone minus", "-", .error (.malformedAtom "-".toSlice)⟩,
    ⟨"Error minus then letters", "-x", .error (.malformedAtom "-x".toSlice)⟩,
    ⟨"Dot ends identifier", "foo.bar", pure (.identifier "foo".toSlice)⟩,
    ⟨"Error quote inside atom", "abc\"546\"", .error (.malformedAtom "abc\"546\"".toSlice)⟩,
    ⟨"Error quote inside atom stops at space", "abc\"x y\"",
      .error (.malformedAtom "abc\"x".toSlice)⟩,
  ]

abbrev TestSuite :=
  TestSuite.TestSuite Input Output

def suite : TestSuite :=
  ⟨checker, cases⟩

end LexerTest
