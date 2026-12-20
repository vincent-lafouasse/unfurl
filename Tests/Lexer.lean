module

import all Unfurl.SExpr
import Unfurl.Core.ByteSlice

public import Tests.Infra.Instances
public import Tests.Infra.TestSuite

namespace LexerTest

namespace Basic

open SExpr

def abc : ByteSlice :=
  Option.get! (ByteArray.ofString "abc")

def bc : ByteSlice :=
  Option.get! (ByteArray.ofString "bc")

def ab : ByteSlice :=
  Option.get! (ByteArray.ofString "ab")

def emptySlice : ByteSlice :=
  ByteArray.empty

-- "xabc" sliced to "abc": the slice does not start at 0 in its array
def offsetAbc : ByteSlice :=
  Option.get! (ByteArray.ofString "xabc") |>.toByteSlice 1

def cursor : Cursor :=
  Cursor.new abc

def emptyCursor : Cursor :=
  Cursor.new emptySlice

def offsetCursor : Cursor :=
  Cursor.new offsetAbc

def tests : Array (String × Bool) :=
  #[
    -- atEnd
    ("atEnd on empty", emptyCursor.atEnd),
    ("not atEnd at start", not cursor.atEnd),
    ("not atEnd at last byte", not cursor.advance.advance.atEnd),
    ("atEnd past last byte", cursor.advance.advance.advance.atEnd),
    -- front?
    ("front? first byte", cursor.front? == .some 'a'.toUInt8),
    ("front? second byte", cursor.advance.front? == .some 'b'.toUInt8),
    ("front? last byte", cursor.advance.advance.front? == .some 'c'.toUInt8),
    ("front? at eof", cursor.advance.advance.advance.front? == .none),
    ("front? on empty", emptyCursor.front? == .none),
    -- peek?
    ("peek? from first byte", cursor.peek? == .some 'b'.toUInt8),
    ("peek? from second byte", cursor.advance.peek? == .some 'c'.toUInt8),
    ("peek? from last byte", cursor.advance.advance.peek? == .none),
    ("peek? on empty", emptyCursor.peek? == .none),
    ("peek? at eof", cursor.advance.advance.advance.peek? == .none),
    -- peek? is advance then front?
    ("peek? is advance front? at first byte", cursor.peek? == cursor.advance.front?),
    ("peek? is advance front? at second byte", cursor.advance.peek? == cursor.advance.advance.front?),
    ("peek? is advance front? at last byte",
      cursor.advance.advance.peek? == cursor.advance.advance.advance.front?),
    ("peek? is advance front? on empty", emptyCursor.peek? == emptyCursor.advance.front?),
    -- advance stops at eof
    ("advance on empty", emptyCursor.advance == emptyCursor),
    ("advance at eof", cursor.advance.advance.advance.advance == cursor.advance.advance.advance),
    -- advanceWhileByte
    ("advanceWhileByte never", cursor.advanceWhileByte (λ _ => false) == cursor),
    ("advanceWhileByte one byte", cursor.advanceWhileByte (· == 'a'.toUInt8) == cursor.advance),
    ("advanceWhileByte two bytes", cursor.advanceWhileByte (· != 'c'.toUInt8) == cursor.advance.advance),
    ("advanceWhileByte always", cursor.advanceWhileByte (λ _ => true) == cursor.advance.advance.advance),
    ("advanceWhileByte on empty", emptyCursor.advanceWhileByte (λ _ => true) == emptyCursor),
    -- skip
    ("skip 0", cursor.skip 0 == cursor),
    ("skip 1", cursor.skip 1 == cursor.advance),
    ("skip 2", cursor.skip 2 == cursor.advance.advance),
    ("skip all", (cursor.skip 3).atEnd),
    ("skip past end", cursor.skip 5 == cursor.skip 3),
    ("skip on empty", emptyCursor.skip 2 == emptyCursor),
    -- take
    ("take 0 slice", (cursor.take 0).1 == emptySlice),
    ("take 0 cursor", (cursor.take 0).2 == cursor),
    ("take 2 slice", (cursor.take 2).1 == ab),
    ("take 2 cursor", (cursor.take 2).2 == cursor.skip 2),
    ("take 2 after advance", (cursor.advance.take 2).1 == bc),
    ("take all slice", (cursor.take 3).1 == abc),
    ("take past end slice", (cursor.take 5).1 == abc),
    ("take past end cursor", (cursor.take 5).2 == cursor.skip 3),
    ("take past end after advance", (cursor.advance.take 5).1 == bc),
    ("take on empty", (emptyCursor.take 2).1 == emptySlice),
    -- slice not starting at 0
    ("offset front?", offsetCursor.front? == .some 'a'.toUInt8),
    ("offset peek?", offsetCursor.peek? == .some 'b'.toUInt8),
    ("offset take all", (offsetCursor.take 3).1 == abc),
    ("offset take after advance", (offsetCursor.advance.take 2).1 == bc),
    ("offset skip all", (offsetCursor.skip 3).atEnd),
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
  Except Error Token

abbrev Case :=
  TestSuite.Case Input Output

def formatSuccess (caseName : String) : String :=
  s!"{caseName} OK"

def formatFailure (case : Case) (actual : Output) : String :=
  s!"{case.name}\n" ++ s!"for input\n\t{case.input}\n" ++ s!"expected\n\t{case.expected}\n" ++
    s!"was\n\t{actual}\n"

def run (input : Input) : Output :=
  Cursor.new input.toUTF8 |> nextToken |> Except.map Prod.fst

def slice (s : String) : ByteSlice :=
  Option.get! (ByteArray.ofString s)

def report (case : Case) (actual : Output) : String :=
  if case.expected == actual then formatSuccess case.name else formatFailure case actual

abbrev Checker :=
  TestSuite.Checker Input Output

def checker : Checker :=
  ⟨run, report⟩

def cases : List Case :=
  [
    ⟨"LParen no whitespace", "(", pure .leftParen⟩,
    ⟨"RParen no whitespace", ")", pure .rightParen⟩,
    ⟨"LParen leading whitespace", "   \t\t\t\n\n\n\n(", pure .leftParen⟩,
    ⟨"RParen leading whitespace", "\r\r\r\t\t\t\n\n\n\n)", pure .rightParen⟩,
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
    ⟨"Comment before token", "; comment\n(", pure .leftParen⟩,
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

namespace LexerTest.Tokenize

open SExpr

abbrev Input :=
  String

abbrev Output :=
  Except Error (List Token)

abbrev Case :=
  TestSuite.Case Input Output

partial def tokenize (l : Cursor) (acc : Array Token) : Except Error (List Token) := do
  let (tok, l) ← nextToken l
  let acc := acc.push tok
  if tok == .eof then
    pure acc.toList
  else
    tokenize l acc

def run (input : Input) : Output :=
  tokenize (Cursor.new input.toUTF8) #[]

def report (case : Case) (actual : Output) : String :=
  s!"{case.name}\n" ++ s!"for input\n\t{case.input}\n" ++ s!"expected\n\t{case.expected}\n" ++
    s!"was\n\t{actual}\n"

abbrev Checker :=
  TestSuite.Checker Input Output

def checker : Checker :=
  ⟨run, report⟩

def ident (s : String) : Token :=
  .identifier (slice s)

def str (s : String) : Token :=
  .string (slice s)

def cases : List Case :=
  [
    -- structure
    ⟨"Empty", "", pure [.eof]⟩,
    ⟨"Whitespace only", " \t\r\n ", pure [.eof]⟩,
    ⟨"Parens", "()", pure [.leftParen, .rightParen, .eof]⟩,
    ⟨"Nested parens", "((()))", pure [.leftParen, .leftParen, .leftParen, .rightParen, .rightParen, .rightParen, .eof]⟩,
    ⟨"List of identifiers", "(a b c)", pure [.leftParen, ident "a", ident "b", ident "c", .rightParen, .eof]⟩,
    ⟨"Nested lists", "((a) (b c))",
      pure [.leftParen, .leftParen, ident "a", .rightParen, .leftParen, ident "b", ident "c", .rightParen, .rightParen, .eof]⟩,
    ⟨"Mixed atoms", "(foo 123 -4 \"bar\")",
      pure [.leftParen, ident "foo", .integer 123, .integer (-4), str "bar", .rightParen, .eof]⟩,
    ⟨"No whitespace around parens", "(a)(b)",
      pure [.leftParen, ident "a", .rightParen, .leftParen, ident "b", .rightParen, .eof]⟩,
    ⟨"Parens around integer", "(-5)", pure [.leftParen, .integer (-5), .rightParen, .eof]⟩,
    ⟨"Parens around string", "(\"x\")", pure [.leftParen, str "x", .rightParen, .eof]⟩,
    ⟨"Parens around empty string", "(\"\")", pure [.leftParen, str "", .rightParen, .eof]⟩,
    ⟨"Mixed whitespace between tokens", "a\t\r\nb", pure [ident "a", ident "b", .eof]⟩,
    ⟨"Trailing whitespace", "a  \n", pure [ident "a", .eof]⟩,
    -- identifiers and integers
    ⟨"Identifier with underscores", "_a_b", pure [ident "_a_b", .eof]⟩,
    ⟨"Integers in list", "(0 -1 10 -10)",
      pure [.leftParen, .integer 0, .integer (-1), .integer 10, .integer (-10), .rightParen, .eof]⟩,
    ⟨"Large integer", "123456789012345678901234567890",
      pure [.integer 123456789012345678901234567890, .eof]⟩,
    ⟨"Error hyphen in identifier", "a-b", .error (.malformedAtom (slice "a-b"))⟩,
    ⟨"Error trailing hyphen", "abc-", .error (.malformedAtom (slice "abc-"))⟩,
    ⟨"Error hyphen after underscore", "_-", .error (.malformedAtom (slice "_-"))⟩,
    ⟨"Error double hyphen", "--out", .error (.malformedAtom (slice "--out"))⟩,
    ⟨"Error hyphenated identifier in list", "(foo-bar)", .error (.malformedAtom (slice "foo-bar"))⟩,
    -- comments
    ⟨"Comment between tokens", "(a ; c\n b)", pure [.leftParen, ident "a", ident "b", .rightParen, .eof]⟩,
    ⟨"Comment at end without newline", "a ; c", pure [ident "a", .eof]⟩,
    ⟨"Comment directly after identifier", "abc;c\ndef", pure [ident "abc", ident "def", .eof]⟩,
    ⟨"Comment directly after integer", "12;c\n34", pure [.integer 12, .integer 34, .eof]⟩,
    ⟨"Comment directly after paren", "(;c\n)", pure [.leftParen, .rightParen, .eof]⟩,
    ⟨"Comment directly after string", "\"a\";c", pure [str "a", .eof]⟩,
    ⟨"Consecutive comments", "; a\n;b\n;c\nx", pure [ident "x", .eof]⟩,
    ⟨"Comment containing quote", "; \"\nx", pure [ident "x", .eof]⟩,
    ⟨"Comment containing parens", "; (\nx)", pure [ident "x", .rightParen, .eof]⟩,
    -- strings
    ⟨"Consecutive strings", "\"a\" \"b\"", pure [str "a", str "b", .eof]⟩,
    ⟨"Semicolon inside string", "\"a;b\" c", pure [str "a;b", ident "c", .eof]⟩,
    ⟨"Parens inside string", "\"(a)\"", pure [str "(a)", .eof]⟩,
    ⟨"Tab inside string", "\"a\tb\"", pure [str "a\tb", .eof]⟩,
    -- escapes, kept verbatim in the token
    ⟨"Escape newline", "\"\\n\"", pure [str "\\n", .eof]⟩,
    ⟨"Escape tab", "\"\\t\"", pure [str "\\t", .eof]⟩,
    ⟨"Escape backspace", "\"\\b\"", pure [str "\\b", .eof]⟩,
    ⟨"Escape carriage return", "\"\\r\"", pure [str "\\r", .eof]⟩,
    ⟨"Escape backslash", "\"\\\\\"", pure [str "\\\\", .eof]⟩,
    ⟨"Escape double quote", "\"\\\"\"", pure [str "\\\"", .eof]⟩,
    ⟨"Escape single quote", "\"\\'\"", pure [str "\\'", .eof]⟩,
    ⟨"Escape bell", "\"\\a\"", pure [str "\\a", .eof]⟩,
    ⟨"Escape vertical tab", "\"\\v\"", pure [str "\\v", .eof]⟩,
    ⟨"Escape form feed", "\"\\f\"", pure [str "\\f", .eof]⟩,
    ⟨"Escape escape", "\"\\e\"", pure [str "\\e", .eof]⟩,
    ⟨"Escape between text", "\"a\\nb\"", pure [str "a\\nb", .eof]⟩,
    ⟨"Escapes in sequence", "\"\\n\\t\\\\\"", pure [str "\\n\\t\\\\", .eof]⟩,
    ⟨"Escaped quote does not end string", "\"a\\\"b\" c", pure [str "a\\\"b", ident "c", .eof]⟩,
    ⟨"Escaped backslash before closing quote", "\"a\\\\\" b", pure [str "a\\\\", ident "b", .eof]⟩,
    ⟨"Escaped quote at end is unterminated", "\"a\\\"", .error (.unterminatedString 0)⟩,
    -- hex escapes, always two hex digits
    ⟨"Hex escape", "\"\\x41\"", pure [str "\\x41", .eof]⟩,
    ⟨"Hex escape lowercase", "\"\\xff\"", pure [str "\\xff", .eof]⟩,
    ⟨"Hex escape uppercase", "\"\\xFF\"", pure [str "\\xFF", .eof]⟩,
    ⟨"Hex escape mixed case", "\"\\xaB\"", pure [str "\\xaB", .eof]⟩,
    ⟨"Hex escape DEL", "\"\\x7f\"", pure [str "\\x7f", .eof]⟩,
    ⟨"Hex escapes in sequence", "\"\\x41\\x42\"", pure [str "\\x41\\x42", .eof]⟩,
    ⟨"Hex escape followed by digit", "\"\\x412\"", pure [str "\\x412", .eof]⟩,
    ⟨"Error hex escape bad first digit", "\"\\xg0\"", .error (.invalidEscape (slice "\\xg"))⟩,
    ⟨"Error hex escape bad second digit", "\"\\x0g\"", .error (.invalidEscape (slice "\\x0g"))⟩,
    ⟨"Error hex escape space", "\"\\x 1\"", .error (.invalidEscape (slice "\\x "))⟩,
    -- escapes cut short by the closing quote, a newline, or eof
    ⟨"Error hex escape one digit then quote", "\"\\x1\"", .error (.unterminatedEscape (slice "\\x1"))⟩,
    ⟨"Error hex escape no digits then quote", "\"\\x\"", .error (.unterminatedEscape (slice "\\x"))⟩,
    ⟨"Error hex escape one digit then newline", "\"\\x4\n\"", .error (.unterminatedEscape (slice "\\x4"))⟩,
    ⟨"Error hex escape no digits then newline", "\"\\x\n\"", .error (.unterminatedEscape (slice "\\x"))⟩,
    ⟨"Error backslash then newline", "\"\\\n\"", .error (.unterminatedEscape (slice "\\"))⟩,
    ⟨"Error hex escape one digit then eof", "\"\\x4", .error (.unterminatedEscape (slice "\\x4"))⟩,
    ⟨"Error hex escape no digits then eof", "\"\\x", .error (.unterminatedEscape (slice "\\x"))⟩,
    ⟨"Error backslash then eof", "\"a\\", .error (.unterminatedEscape (slice "\\"))⟩,
    -- unknown escapes
    ⟨"Error uppercase X", "\"\\X41\"", .error (.invalidEscape (slice "\\X"))⟩,
    ⟨"Error unknown escape", "\"\\q\"", .error (.invalidEscape (slice "\\q"))⟩,
    ⟨"Error uppercase N escape", "\"\\N\"", .error (.invalidEscape (slice "\\N"))⟩,
    ⟨"Error question mark escape", "\"\\?\"", .error (.invalidEscape (slice "\\?"))⟩,
    ⟨"Error backslash space", "\"\\ \"", .error (.invalidEscape (slice "\\ "))⟩,
    ⟨"Error invalid escape after tokens", "(a \"\\q\")", .error (.invalidEscape (slice "\\q"))⟩,
    ⟨"First invalid escape wins", "\"\\q\\z\"", .error (.invalidEscape (slice "\\q"))⟩,
    -- unterminated strings, positioned at the opening quote
    ⟨"Unterminated lone quote", "\"", .error (.unterminatedString 0)⟩,
    ⟨"Unterminated with content", "\"abc", .error (.unterminatedString 0)⟩,
    ⟨"Unterminated after tokens", "(foo \"abc", .error (.unterminatedString 5)⟩,
    ⟨"Unterminated after complete string", "\"a\" \"b", .error (.unterminatedString 4)⟩,
    ⟨"Unterminated swallows closing paren", "(\"a)", .error (.unterminatedString 1)⟩,
    ⟨"Raw newline ends string", "\"a\nb\"", .error (.unterminatedString 0)⟩,
    ⟨"Raw newline right after opening quote", "\"\n\"", .error (.unterminatedString 0)⟩,
    ⟨"Raw newline in string after tokens", "(x \"a\n\")", .error (.unterminatedString 3)⟩,
    ⟨"Unterminated after comment", "; c\n\"a", .error (.unterminatedString 4)⟩,
    -- atoms adjoined to strings
    ⟨"Error identifier then string in list", "(a b\"c\")", .error (.malformedAtom (slice "b\"c\""))⟩,
    ⟨"Error integer then string", "1\"a\"", .error (.malformedAtom (slice "1\"a\""))⟩,
    ⟨"Error string then identifier", "\"abc\"def", .error (.malformedAtom (slice "\"abc\"def"))⟩,
    ⟨"Error string then integer", "\"a\"1", .error (.malformedAtom (slice "\"a\"1"))⟩,
    ⟨"Error string then string", "\"a\"\"b\"", .error (.malformedAtom (slice "\"a\"\"b\""))⟩,
    -- errors after valid tokens
    ⟨"Error hash in list", "(a #)", .error (.unrecognizedChar '#')⟩,
    ⟨"Dot after identifier fails on next token", "foo.bar", .error (.unrecognizedChar '.')⟩,
    ⟨"Error leading zero in list", "(1 007)", .error (.malformedAtom (slice "007"))⟩,
    ⟨"Error -0 in list", "(x -0)", .error (.malformedAtom (slice "-0"))⟩,
    ⟨"Error control char after identifier", "a\x01", .error (.unrecognizedChar '\x01')⟩,
    ⟨"First error wins", "# @", .error (.unrecognizedChar '#')⟩,
  ]

abbrev TestSuite :=
  TestSuite.TestSuite Input Output

def suite : TestSuite :=
  ⟨checker, cases⟩

end LexerTest.Tokenize
