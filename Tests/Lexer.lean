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

def tests : Array (String × Bool) :=
  #[
    -- eof
    ("eof on empty", emptyLexer.eof),
    ("not eof at start", not lexer.eof),
    ("not eof at last byte", not lexer.advance.advance.eof),
    ("eof past last byte", lexer.advance.advance.advance.eof),
    -- get?
    ("get? first byte", lexer.get? == .some 'a'.toUInt8),
    ("get? second byte", lexer.advance.get? == .some 'b'.toUInt8),
    ("get? last byte", lexer.advance.advance.get? == .some 'c'.toUInt8),
    ("get? at eof", lexer.advance.advance.advance.get? == .none),
    ("get? on empty", emptyLexer.get? == .none),
    -- peek?
    ("peek? from first byte", lexer.peek? == .some 'b'.toUInt8),
    ("peek? from second byte", lexer.advance.peek? == .some 'c'.toUInt8),
    ("peek? from last byte", lexer.advance.advance.peek? == .none),
    ("peek? on empty", emptyLexer.peek? == .none),
    ("peek? at eof", lexer.advance.advance.advance.peek? == .none),
    -- peek? is advance then get?
    ("peek? is advance get? at first byte", lexer.peek? == lexer.advance.get?),
    ("peek? is advance get? at second byte", lexer.advance.peek? == lexer.advance.advance.get?),
    ("peek? is advance get? at last byte",
      lexer.advance.advance.peek? == lexer.advance.advance.advance.get?),
    ("peek? is advance get? on empty", emptyLexer.peek? == emptyLexer.advance.get?),
    -- advance stops at eof
    ("advance on empty", emptyLexer.advance == emptyLexer),
    ("advance at eof", lexer.advance.advance.advance.advance == lexer.advance.advance.advance),
    -- advanceWhile'
    ("advanceWhile' never", lexer.advanceWhile' (λ _ => false) == lexer),
    ("advanceWhile' one byte", lexer.advanceWhile' (· == 'a'.toUInt8) == lexer.advance),
    ("advanceWhile' two bytes", lexer.advanceWhile' (· != 'c'.toUInt8) == lexer.advance.advance),
    ("advanceWhile' always", lexer.advanceWhile' (λ _ => true) == lexer.advance.advance.advance),
    ("advanceWhile' on empty", emptyLexer.advanceWhile' (λ _ => true) == emptyLexer),
    -- skip
    ("skip 0", lexer.skip 0 == lexer),
    ("skip 1", lexer.skip 1 == lexer.advance),
    ("skip 2", lexer.skip 2 == lexer.advance.advance),
    ("skip all", (lexer.skip 3).eof),
    ("skip past end", lexer.skip 5 == lexer.skip 3),
    ("skip on empty", emptyLexer.skip 2 == emptyLexer),
    -- take
    ("take 0 slice", (lexer.take 0).2 == emptySlice),
    ("take 0 lexer", (lexer.take 0).1 == lexer),
    ("take 2 slice", (lexer.take 2).2 == ab),
    ("take 2 lexer", (lexer.take 2).1 == lexer.skip 2),
    ("take 2 after advance", (lexer.advance.take 2).2 == bc),
    ("take all slice", (lexer.take 3).2 == abc),
    ("take past end slice", (lexer.take 5).2 == abc),
    ("take past end lexer", (lexer.take 5).1 == lexer.skip 3),
    ("take past end after advance", (lexer.advance.take 5).2 == bc),
    ("take on empty", (emptyLexer.take 2).2 == emptySlice),
    -- slice not starting at 0
    ("offset get?", offsetLexer.get? == .some 'a'.toUInt8),
    ("offset peek?", offsetLexer.peek? == .some 'b'.toUInt8),
    ("offset take all", (offsetLexer.take 3).2 == abc),
    ("offset take after advance", (offsetLexer.advance.take 2).2 == bc),
    ("offset skip all", (offsetLexer.skip 3).eof),
  ]

def testLexerBasicFailures : Array String :=
  let failures := Array.filter (λ (_, passed) => not passed) tests
  let (names, _) := Array.unzip failures
  names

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
  Lexer.new input.toUTF8.toByteSlice |>.nextToken |> Except.map Prod.snd

def slice (s : String) : ByteSlice :=
  (ByteArray.ofString s).get! |>.toByteSlice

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
    ⟨"Identifier no whitespace", "abc", pure (.identifier (slice "abc"))⟩,
    ⟨"Identifier leading whitespace", "  \t\n abc", pure (.identifier (slice "abc"))⟩,
    ⟨"Identifier single letter", "x", pure (.identifier (slice "x"))⟩,
    ⟨"Identifier with digits", "abc123", pure (.identifier (slice "abc123"))⟩,
    ⟨"Identifier mixed case", "fooBar", pure (.identifier (slice "fooBar"))⟩,
    ⟨"String no whitespace", "\"hello\"", pure (.string (slice "hello"))⟩,
    ⟨"String leading whitespace", "  \t\n \"hello\"", pure (.string (slice "hello"))⟩,
    ⟨"String empty", "\"\"", pure (.string (slice ""))⟩,
    ⟨"String with spaces", "\"a b c\"", pure (.string (slice "a b c"))⟩,
    ⟨"Integer no whitespace", "123", pure (.integer 123)⟩,
    ⟨"Integer leading whitespace", "  \t\n 123", pure (.integer 123)⟩,
    ⟨"Integer zero", "0", pure (.integer 0)⟩,
    ⟨"Integer negative", "-42", pure (.integer (-42))⟩,
    ⟨"Integer negative leading whitespace", "  \t\n -42", pure (.integer (-42))⟩,
    ⟨"Integer reject 00", "00", .error (.malformedAtom (slice "00"))⟩,
    ⟨"Integer reject -0", "-0", .error (.malformedAtom (slice "-0"))⟩,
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
    ⟨"Several comment lines", "; a\n; b\n  abc", pure (.identifier (slice "abc"))⟩,
    ⟨"Comment ends identifier", "abc; comment", pure (.identifier (slice "abc"))⟩,
    ⟨"Comment ends integer", "123; comment", pure (.integer 123)⟩,
    ⟨"Error stray hash", "#", .error (.unrecognizedChar '#')⟩,
    ⟨"Error stray at sign", "@", .error (.unrecognizedChar '@')⟩,
    ⟨"Error digits then letters", "123abc", .error (.malformedAtom (slice "123abc"))⟩,
    ⟨"Error digits then letters leading whitespace", "  \t\n 123abc",
      .error (.malformedAtom (slice "123abc"))⟩,
    ⟨"Error leading zero", "0123", .error (.malformedAtom (slice "0123"))⟩,
    ⟨"Error lone minus", "-", .error (.malformedAtom (slice "-"))⟩,
    ⟨"Error minus then letters", "-x", .error (.malformedAtom (slice "-x"))⟩,
    ⟨"Dot ends identifier", "foo.bar", pure (.identifier (slice "foo"))⟩,
    ⟨"Error quote inside atom", "abc\"546\"", .error (.malformedAtom (slice "abc\"546\""))⟩,
    ⟨"Error quote inside atom stops at space", "abc\"x y\"",
      .error (.malformedAtom (slice "abc\"x"))⟩,
  ]

abbrev TestSuite :=
  TestSuite.TestSuite Input Output

def suite : TestSuite :=
  ⟨checker, cases⟩

end LexerTest
