module

import Unfurl.Core.Escape
import Unfurl.Core.ByteSlice

public import Tests.Infra.Instances
public import Tests.Infra.TestSuite

namespace EscapeTest

open Escape

def hexByte (b : UInt8) : String :=
  let digit (n : UInt8) := "0123456789ABCDEF".toList[n.toNat]!
  String.ofList ['<', digit (b >>> 4), digit (b &&& 0x0f), '>']

def render (bs : List UInt8) : String :=
  let one (b : UInt8) := if 0x20 < b && b < 0x7f then (Char.ofUInt8 b).toString else hexByte b
  "`" ++ String.join (bs.map one) ++ "`"

def renderByte (b : UInt8) : String :=
  render [b]

instance : BEq Error where
  beq
    | .invalid a, .invalid b => a == b
    | .unterminated a, .unterminated b => a == b
    | _, _ => false

instance : ToString Error where
  toString
    | .invalid lexeme => s!"invalid {render lexeme.toByteArray.toList}"
    | .unterminated lexeme => s!"unterminated {render lexeme.toByteArray.toList}"

def bytes (s : String) : List UInt8 :=
  s.toUTF8.toList

def byte (c : Char) : UInt8 :=
  c.toUInt8

def allBytes : List UInt8 :=
  (List.range 256).map Nat.toUInt8

def backslash : UInt8 :=
  byte '\\'

def quote : UInt8 :=
  byte '"'

def newline : UInt8 :=
  byte '\n'

def simpleEscapes : List (UInt8 × UInt8) :=
  [
    (byte 'n', 0x0a),
    (byte 't', 0x09),
    (byte 'r', 0x0d),
    (byte 'b', 0x08),
    (byte 'a', 0x07),
    (byte 'v', 0x0b),
    (byte 'f', 0x0c),
    (byte 'e', 0x1b),
    (byte '\\', 0x5c),
    (byte '"', 0x22),
    (byte '\'', 0x27),
  ]

def hexDigits : List (UInt8 × UInt8) :=
  let digits (s : String) (base : Nat) : List (UInt8 × UInt8) :=
    (bytes s).zipIdx.map λ (c, i) => (c, (base + i).toUInt8)
  digits "0123456789" 0 ++ digits "abcdef" 10 ++ digits "ABCDEF" 10

def isLetter (b : UInt8) : Bool :=
  simpleEscapes.any (·.fst == b)

def isEscapedByte (b : UInt8) : Bool :=
  simpleEscapes.any (·.snd == b)

def isHexDigit (b : UInt8) : Bool :=
  hexDigits.any (·.fst == b)

def lookupTests : List (String × Bool) :=
  simpleEscapes.map (λ (l, b) => (s!"byteOfLetter? {renderByte l}", byteOfLetter? l == some b)) ++
  (allBytes.filter (!isLetter ·)).map (λ b => (s!"byteOfLetter? {renderByte b} is none", byteOfLetter? b == none)) ++
  simpleEscapes.map (λ (l, b) => (s!"letterOfByte? {renderByte b}", letterOfByte? b == some l)) ++
  (allBytes.filter (!isEscapedByte ·)).map
    (λ b => (s!"letterOfByte? {renderByte b} is none", letterOfByte? b == none)) ++
  allBytes.map (λ b => (s!"letterOfByte? {renderByte b} round trips", (letterOfByte? b).bind byteOfLetter? |>.all (· == b))) ++
  allBytes.map (λ b => (s!"byteOfLetter? {renderByte b} round trips", (byteOfLetter? b).bind letterOfByte? |>.all (· == b))) ++
  hexDigits.map (λ (d, n) => (s!"nibbleOfHexDigit? {renderByte d}", nibbleOfHexDigit? d == some n)) ++
  (allBytes.filter (!isHexDigit ·)).map
    (λ b => (s!"nibbleOfHexDigit? {renderByte b} is none", nibbleOfHexDigit? b == none)) ++
  (List.range 16).map λ n =>
    (s!"hexDigitOfNibble {n}", hexDigits.lookup (hexDigitOfNibble n.toUInt8) == some n.toUInt8)

def lookupFailures : List String :=
  lookupTests.filter (!·.snd) |>.map Prod.fst

abbrev Input :=
  List UInt8 × Nat

abbrev Output :=
  Except Error (UInt8 × Nat)

abbrev Case :=
  TestSuite.Case Input Output

def lexeme (bs : List UInt8) : ByteSlice :=
  ByteArray.mk bs.toArray

def run (input : Input) : Output :=
  let (source, start) := input
  let atBackslash := { Cursor.new (ByteArray.mk source.toArray) with index := start }
  parse atBackslash |>.map λ (b, l) => (b, l.index)

def renderOutput : Output → String
  | .ok (b, i) => s!"ok {hexByte b} at {i}"
  | .error e => s!"error {e}"

def report (case : Case) (actual : Output) : String :=
  if case.expected == actual then
    s!"{case.name} OK"
  else
    s!"{case.name}\nfor input\n\t{render case.input.fst} at {case.input.snd}\nexpected\n\t{renderOutput case.expected}\nwas\n\t{renderOutput actual}\n"

def prefixes : List (List UInt8) :=
  [[], bytes "ab"]

def suffixes : List (List UInt8) :=
  [[], bytes "z", bytes "2", [quote], [backslash], [newline]]

def everywhere : List (List UInt8 × List UInt8) :=
  prefixes.flatMap λ pre => suffixes.map (pre, ·)

def once : List (List UInt8 × List UInt8) :=
  [(bytes "ab", bytes "z")]

def inContext (placements : List (List UInt8 × List UInt8)) (name : String) (escape : List UInt8)
    (expected : Nat → Output) : List Case :=
  placements.map λ (pre, post) =>
    ⟨s!"{name} after {render pre} before {render post}", (pre ++ escape ++ post, pre.length), expected pre.length⟩

def atEof (name : String) (escape : List UInt8) (expected : Output) : List Case :=
  prefixes.map λ pre => ⟨s!"{name} after {render pre} at eof", (pre ++ escape, pre.length), expected⟩

def simpleCases : List Case :=
  simpleEscapes.flatMap λ (l, b) =>
    inContext (if l == byte 'n' then everywhere else once) s!"simple escape {renderByte l}" [backslash, l] λ start => .ok (b, start + 2)

def hexCases : List Case :=
  hexDigits.flatMap λ (hi, h) =>
    hexDigits.flatMap λ (lo, n) =>
      inContext (if hi == byte '4' && lo == byte '1' then everywhere else once) s!"hex escape {renderByte hi} {renderByte lo}" [backslash, byte 'x', hi, lo] λ start =>
        .ok (h * 16 + n, start + 4)

def unknownEscapeCases : List Case :=
  (allBytes.filter λ b => !isLetter b && b != byte 'x' && b != newline).flatMap λ b =>
    inContext (if b == byte 'q' then everywhere else once) s!"unknown escape {renderByte b}" [backslash, b] λ _ => .error (.invalid (lexeme [backslash, b]))

def badHexDigit (b : UInt8) : Bool :=
  !isHexDigit b && b != quote && b != newline

def badFirstHexDigitCases : List Case :=
  (allBytes.filter badHexDigit).flatMap λ b =>
    let escape := [backslash, byte 'x', b, byte '0']
    inContext (if b == byte 'g' then everywhere else once) s!"bad first hex digit {renderByte b}" escape λ _ => .error (.invalid (lexeme escape))

def badSecondHexDigitCases : List Case :=
  (allBytes.filter badHexDigit).flatMap λ b =>
    let escape := [backslash, byte 'x', byte '0', b]
    inContext (if b == byte 'g' then everywhere else once) s!"bad second hex digit {renderByte b}" escape λ _ =>
      .error (.invalid (lexeme escape))

def cutShort (name : String) (escape : List UInt8) : List Case :=
  let expected := .error (.unterminated (lexeme escape))
  atEof s!"{name}" escape expected ++
    prefixes.flatMap λ pre =>
      [quote, newline].map λ cut =>
        ⟨s!"{name} cut by {renderByte cut} after {render pre}", (pre ++ escape ++ [cut], pre.length), expected⟩

def unterminatedCases : List Case :=
  atEof "backslash" [backslash] (.error (.unterminated (lexeme [backslash]))) ++
    prefixes.map (λ pre =>
      ⟨s!"backslash newline after {render pre}", (pre ++ [backslash, newline], pre.length),
        .error (.unterminated (lexeme [backslash]))⟩) ++
    cutShort "hex no digits" [backslash, byte 'x'] ++
    hexDigits.flatMap λ (d, _) => cutShort s!"hex one digit {renderByte d}" [backslash, byte 'x', d]

def cases : List Case :=
  simpleCases ++ hexCases ++ unknownEscapeCases ++ badFirstHexDigitCases ++ badSecondHexDigitCases ++
    unterminatedCases

def suite : TestSuite.TestSuite Input Output :=
  ⟨⟨run, report⟩, cases⟩

end EscapeTest
