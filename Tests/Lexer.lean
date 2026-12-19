module

import all Unfurl.SExpr
import Unfurl.Core.ByteSlice

public import Tests.Infra.Instances
public import Tests.Infra.TestSuite

namespace LexerTest

namespace Basic

open SExpr

def abc : ByteSlice :=
  (ByteArray.ofString "abc").get! |>.toByteSlice

def bc : ByteSlice :=
  (ByteArray.ofString "bc").get! |>.toByteSlice

def ab : ByteSlice :=
  (ByteArray.ofString "ab").get! |>.toByteSlice

def emptySlice : ByteSlice :=
  ByteArray.empty.toByteSlice

-- "xabc" sliced to "abc": the slice does not start at 0 in its array
def offsetAbc : ByteSlice :=
  (ByteArray.ofString "xabc").get! |>.toByteSlice 1

def lexer : Lexer :=
  Lexer.new abc

def emptyLexer : Lexer :=
  Lexer.new emptySlice

def offsetLexer : Lexer :=
  Lexer.new offsetAbc

def tests : Array Bool :=
  #[
    -- eof
    emptyLexer.eof,
    not lexer.eof,
    not lexer.advance.advance.eof,
    lexer.advance.advance.advance.eof,
    -- get?
    lexer.get? == .some 'a'.toUInt8,
    lexer.advance.get? == .some 'b'.toUInt8,
    lexer.advance.advance.get? == .some 'c'.toUInt8,
    lexer.advance.advance.advance.get? == .none,
    emptyLexer.get? == .none,
    -- peek?
    lexer.peek? == .some 'b'.toUInt8,
    lexer.advance.peek? == .some 'c'.toUInt8,
    lexer.advance.advance.peek? == .none,
    emptyLexer.peek? == .none,
    lexer.advance.advance.advance.peek? == .none,
    -- peek? is advance then get?
    lexer.peek? == lexer.advance.get?,
    lexer.advance.peek? == lexer.advance.advance.get?,
    lexer.advance.advance.peek? == lexer.advance.advance.advance.get?,
    emptyLexer.peek? == emptyLexer.advance.get?,
    -- advance stops at eof
    emptyLexer.advance == emptyLexer,
    lexer.advance.advance.advance.advance == lexer.advance.advance.advance,
    -- advanceWhile
    lexer.advanceWhile (λ _ => false) == lexer,
    lexer.advanceWhile (· == 'a'.toUInt8) == lexer.advance,
    lexer.advanceWhile (· != 'c'.toUInt8) == lexer.advance.advance,
    lexer.advanceWhile (λ _ => true) == lexer.advance.advance.advance,
    emptyLexer.advanceWhile (λ _ => true) == emptyLexer,
    -- skip
    lexer.skip 0 == lexer,
    lexer.skip 1 == lexer.advance,
    lexer.skip 2 == lexer.advance.advance,
    (lexer.skip 3).eof,
    lexer.skip 5 == lexer.skip 3,
    emptyLexer.skip 2 == emptyLexer,
    -- take
    (lexer.take 0).2 == emptySlice,
    (lexer.take 0).1 == lexer,
    (lexer.take 2).2 == ab,
    (lexer.take 2).1 == lexer.skip 2,
    (lexer.advance.take 2).2 == bc,
    (lexer.take 3).2 == abc,
    (lexer.take 5).2 == abc,
    (lexer.take 5).1 == lexer.skip 3,
    (lexer.advance.take 5).2 == bc,
    (emptyLexer.take 2).2 == emptySlice,
    -- slice not starting at 0
    offsetLexer.get? == .some 'a'.toUInt8,
    offsetLexer.peek? == .some 'b'.toUInt8,
    (offsetLexer.take 3).2 == abc,
    (offsetLexer.advance.take 2).2 == bc,
    (offsetLexer.skip 3).eof,
  ]

def testLexerBasicFailures : Array Nat :=
  let failures := Array.filter (λ (passed, _) => not passed) (Array.zipIdx tests)
  let (_, indices) := Array.unzip failures
  indices

end Basic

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
