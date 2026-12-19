module

import Unfurl.Core

namespace SExpr

structure Lexer where
  source : ByteSlice
  index : Nat
  deriving BEq

namespace Lexer

def new (source : ByteSlice) : Lexer := { source, index := 0 }

variable (l : Lexer)

def eof : Bool := l.index >= l.source.size

def advance : Lexer := if l.eof then l else { l with index := l.index + 1 }

partial def skip (l : Lexer) (n : Nat) : Lexer :=
  if n == 0 then l else l.advance.skip (n - 1)

def take (l : Lexer) (n : Nat) : Lexer × ByteSlice :=
  (l.skip n, l.source.slice (l.index) (l.index + n))

def get? : Option UInt8 := l.source.get? l.index

def lookingAtString (l : Lexer) (s : String.Slice) : Bool :=
  (l.source.slice l.index).startsWith s

def peekingAtString (l : Lexer) (s : String.Slice) : Bool :=
  l.advance.lookingAtString s

def lookingAtChar (l : Lexer) (c : Char) : Bool :=
  l.get?.filter (λ x => x == c) |>.isSome

def peekingAtChar (l : Lexer) (c : Char) : Bool :=
  l.advance.lookingAtChar c

def peek? : Option UInt8 := l.advance.get?

partial def advanceWhile (l : Lexer) (pred : Lexer → Bool) :=
  if not l.eof && pred l then l.advance.advanceWhile pred else l

def advanceWhile' (l : Lexer) (pred : UInt8 → Bool) :=
  l.advanceWhile (λ l => l.get?.filter pred |>.isSome)

end Lexer

inductive Token where
  | lParen
  | rParen
  | identifier (ident : ByteSlice)
  | string (s : ByteSlice)
  | integer (i : Int)
  | eof
  deriving BEq

instance : ToString Token where
  toString tok :=
    match tok with
    | .lParen => "Lparen"
    | .rParen => "Rparen"
    | .identifier id => s!"Identifier({id})"
    | .string s => s!"String({s})"
    | .integer i => s!"Integer({i})"
    | .eof => "Eof"

inductive LexError where
  | unrecognizedChar (c : Char)
  | malformedAtom (lexeme : ByteSlice)
  | unterminatedString (opening : Nat)
  | invalidEscape (lexeme : ByteSlice)
  | unterminatedEscape (lexeme : ByteSlice)
  deriving BEq

instance : ToString LexError where
  toString err :=
    match err with
    | .unrecognizedChar c => s!"UnrecognizedChar({c})"
    | .malformedAtom lexeme => s!"MalformedAtom({lexeme})"
    | .unterminatedString pos => s!"UnterminatedString({pos})"
    | .invalidEscape lexeme => s!"InvalidEscape({lexeme})"
    | .unterminatedEscape lexeme => s!"UnterminatedEscape({lexeme})"

namespace Atom

def byteInString (s : String.Slice) (b : UInt8) : Bool :=
  s.bytes.find? (λ x => x == b) |>.isSome

def charInGatherSet : UInt8 → Bool :=
  Combinator.either UInt8.isAlphanum (byteInString "\"_-")

def gatherAtom (l : Lexer) : Option (Lexer × ByteSlice) :=
  let pastEndLexer := l.advanceWhile' charInGatherSet
  let len := pastEndLexer.index - l.index
  if len == 0 then none else l.take len

def charInIdentStartSet :=
  Combinator.either UInt8.isAlpha (λ c => c == '_')

def charInIdentSet :=
  Combinator.either charInIdentStartSet UInt8.isDigit

def isValidIdentifier (s : ByteSlice) : Bool :=
  let startOk := s.front?.filter charInIdentStartSet |>.isSome
  let restOk := s.foldl (λ acc b => acc && charInIdentSet b) true
  startOk && restOk

def isValidNat (s : ByteSlice) : Bool :=
  let badLeadingZero := s.size > 1 && s.front? == some '0'.toUInt8
  let hasNonDigit := s.any (Combinator.not UInt8.isDigit)
  s.size != 0 && not (badLeadingZero || hasNonDigit)

def isValidInt (s : ByteSlice) : Bool :=
  match s.front?.map Char.ofUInt8 with
  | .none => false
  | .some '-' => not (s.isString "-0") && isValidNat (s.slice 1)
  | .some _ => isValidNat s

-- ideally i would pass a proof that it's valid but error path should be
-- unreachable so it's fine
def parseNat (s : ByteSlice) : Nat :=
  let fromAscii (c : UInt8) : Nat := (c - '0'.toUInt8).toNat
  ByteSlice.foldl (λ acc byte => 10 * acc + fromAscii byte) 0 s

def parseInt (s : ByteSlice) : Int :=
  let (sign, s) := if s.front? == some '-'.toUInt8 then (-1, s.slice 1) else (1, s)
  sign * parseNat s

def isIntStart (c : UInt8) :=
  UInt8.isDigit c || c == '-'.toUInt8

def parse (l : Lexer) (start : UInt8) : Except LexError (Lexer × Token) :=
  match gatherAtom l with
  | .none => throw (.unrecognizedChar start)
  | .some (pastEndLexer, lexeme) =>
    if isIntStart start then
      (if isValidInt lexeme then pure (pastEndLexer, .integer (parseInt lexeme))
      else throw (.malformedAtom lexeme))
    else
      (if isValidIdentifier lexeme then pure (pastEndLexer, .identifier lexeme)
      else throw (.malformedAtom lexeme))

end Atom

namespace Lexer

def skipWhitespace (l : Lexer) := l.advanceWhile' UInt8.isWhiteSpace

def skipToColumn1 (l : Lexer) := l.advanceWhile' (λ c => c != '\n')

partial def skipTrivia (l : Lexer) : Lexer :=
  let l := if l.lookingAtChar ';' then l.skipToColumn1 else l
  let l := l.skipWhitespace
  if l.lookingAtChar ';' then l.skipTrivia else l

def parseString (l : Lexer) : Except LexError (Lexer × Token) := do
  let endLexer := l.advance.advanceWhile' (λ c => c != '"')
  if endLexer.eof then throw (.unterminatedString l.index) else
    let l := l.advance
    let (_, lexeme) := l.take (endLexer.index - l.index)
    pure (endLexer.advance, .string lexeme)

def nextToken (l : Lexer) : Except LexError (Lexer × Token) := do
  let l := l.skipTrivia
  let some c := l.get? | return (l, .eof)
  let asChar : Char := c
  match asChar with
  | '(' => pure (l.advance, .lParen)
  | ')' => pure (l.advance, .rParen)
  | '"' => l.parseString
  | _ => Atom.parse l c

end Lexer

end SExpr
