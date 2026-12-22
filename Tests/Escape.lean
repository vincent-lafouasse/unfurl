module

import Unfurl.Core.Escape
import Unfurl.Core.ByteSlice

public import Tests.Infra.Instances
public import Tests.Infra.TestSuite

namespace EscapeTest

open Escape

def hexByte (b : UInt8) : String :=
  let digit (n : UInt8) := "0123456789ABCDEF".toList[n.toNat]!
  String.ofList ['0', 'x', digit (b >>> 4), digit (b &&& 0x0f)]

def red (s : String) : String :=
  "\x1b[31m" ++ s ++ "\x1b[0m"

def cyan (s : String) : String :=
  "\x1b[36m" ++ s ++ "\x1b[0m"

def yellow (s : String) : String :=
  "\x1b[33m" ++ s ++ "\x1b[0m"

def bold (s : String) : String :=
  "\x1b[1m" ++ s ++ "\x1b[0m"

def dim (s : String) : String :=
  "\x1b[2m" ++ s ++ "\x1b[0m"

def render (bs : List UInt8) : String :=
  let one (b : UInt8) :=
    match b with
    | 0x5c => red "\\"
    | 0x22 => cyan "\\\""
    | 0x07 => cyan "\\a"
    | 0x08 => cyan "\\b"
    | 0x09 => cyan "\\t"
    | 0x0a => cyan "\\n"
    | 0x0b => cyan "\\v"
    | 0x0c => cyan "\\f"
    | 0x0d => cyan "\\r"
    | 0x1b => cyan "\\e"
    | _ => if 0x20 ≤ b && b < 0x7f then (Char.ofUInt8 b).toString else cyan ("\\x" ++ (hexByte b).drop 2)
  "\"" ++ String.join (bs.map one) ++ "\""

def renderByte (b : UInt8) : String :=
  render [b]

instance : BEq Error where
  beq
    | .invalid a, .invalid b => a == b
    | .unterminated a, .unterminated b => a == b
    | _, _ => false

instance : ToString Error where
  toString
    | .invalid lexeme => s!".invalid {render lexeme.toByteArray.toList}"
    | .unterminated lexeme => s!".unterminated {render lexeme.toByteArray.toList}"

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

def lowerHexDigit (n : UInt8) : Char :=
  "0123456789abcdef".toList[n.toNat]!

def expectedRendering (b : UInt8) : String :=
  match simpleEscapes.find? (·.snd == b) with
  | some (l, _) => String.ofList ['\\', Char.ofUInt8 l]
  | none => String.ofList ['\\', 'x', lowerHexDigit (b >>> 4), lowerHexDigit (b &&& 0x0f)]

def renderTests (_ : Unit) : List (String × Bool) :=
  allBytes.map λ b =>
    let expected := expectedRendering b
    let actual := Escape.render b
    (s!"{bold "FAIL"} render {yellow (hexByte b)}: expected {expected}, was {actual}", actual == expected)

def renderFailures (_ : Unit) : List String :=
  renderTests () |>.filter (!·.snd) |>.map Prod.fst

abbrev Input :=
  List UInt8

abbrev Output :=
  Except Error (UInt8 × ByteSlice)

abbrev Case :=
  TestSuite.Case Input Output

def lexeme (bs : List UInt8) : ByteSlice :=
  ByteArray.mk bs.toArray

def embed (bs : List UInt8) : ByteSlice :=
  let before := bytes "ab"
  let after := bytes "41"
  (lexeme (before ++ bs ++ after)).slice before.length (before.length + bs.length)

def run (input : Input) : Output :=
  let s := embed input
  if h : s.front? = some '\\'.toUInt8 then
    parse s h
  else
    have : Inhabited Output := ⟨.error (.invalid s)⟩
    panic! "escape test input must start with a backslash"

def renderOutput : Output → String
  | .ok (b, rest) => s!".ok (byte {hexByte b}, rest {render rest.toByteArray.toList})"
  | .error e => toString e

def report (case : Case) (actual : Output) : String :=
  if case.expected == actual then
    s!"{case.name} OK"
  else
    s!"{bold "FAIL"} {case.name}\n" ++
    s!"  {dim "input:   "} {render case.input}\n" ++
    s!"  {dim "expected:"} {renderOutput case.expected}\n" ++
    s!"  {dim "actual:  "} {renderOutput actual}\n"

def everywhere : List (List UInt8) :=
  [[], bytes "z", bytes "2", [quote], [backslash], [newline]]

def once : List (List UInt8) :=
  [bytes "z"]

def valid (rests : List (List UInt8)) (name : String) (escape : List UInt8) (byte : UInt8) : List Case :=
  rests.map λ rest => ⟨name, escape ++ rest, .ok (byte, lexeme rest)⟩

def invalid (rests : List (List UInt8)) (name : String) (escape : List UInt8) : List Case :=
  rests.map λ rest => ⟨name, escape ++ rest, .error (.invalid (lexeme escape))⟩

def unterminated (name : String) (escape : List UInt8) : Case :=
  ⟨name, escape, .error (.unterminated (lexeme escape))⟩

def simpleCases : List Case :=
  simpleEscapes.flatMap λ (l, b) =>
    valid (if [byte 'n', quote, backslash, byte '\''].contains l then everywhere else once) "simple escape" [backslash, l] b

def hexCases : List Case :=
  hexDigits.flatMap λ (hi, h) =>
    hexDigits.flatMap λ (lo, n) =>
      valid (if hi == byte '4' && lo == byte '1' then everywhere else once) "hex escape" [backslash, byte 'x', hi, lo] (h * 16 + n)

def unknownEscapeCases : List Case :=
  (allBytes.filter λ b => !isLetter b && b != byte 'x').flatMap λ b =>
    invalid (if b == byte 'q' then everywhere else once) "unknown escape" [backslash, b]

def badFirstHexDigitCases : List Case :=
  (allBytes.filter (!isHexDigit ·)).flatMap λ b =>
    invalid (if b == byte 'g' then everywhere else [bytes "0"]) "bad first hex digit" [backslash, byte 'x', b]

def badSecondHexDigitCases : List Case :=
  (allBytes.filter (!isHexDigit ·)).flatMap λ b =>
    invalid (if b == byte 'g' then everywhere else once) "bad second hex digit" [backslash, byte 'x', byte '0', b]

def unterminatedCases : List Case :=
  unterminated "backslash" [backslash] ::
    unterminated "hex no digits" [backslash, byte 'x'] ::
    hexDigits.map λ (d, _) => unterminated "hex one digit" [backslash, byte 'x', d]

def unnumberedCases : List Case :=
  simpleCases ++ hexCases ++ unknownEscapeCases ++ badFirstHexDigitCases ++ badSecondHexDigitCases ++
    unterminatedCases

def cases : List Case :=
  let total := unnumberedCases.length
  unnumberedCases.zipIdx.map λ (case, i) => { case with name := s!"{yellow s!"#{i + 1}/{total}"} {bold case.name}" }

def suite : TestSuite.TestSuite Input Output :=
  ⟨⟨run, report⟩, cases⟩

end EscapeTest
