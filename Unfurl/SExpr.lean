module

import Unfurl.Core
import Base.Combinator
import Base.Bool

namespace SExpr

inductive Token where
  | leftParen
  | rightParen
  | identifier (ident : ByteSlice)
  | string (s : ByteSlice)
  | integer (i : Int)
  | eof
  deriving BEq

instance : ToString Token where
  toString tok :=
    match tok with
    | .leftParen => "LeftParen"
    | .rightParen => "RightParen"
    | .identifier id => s!"Identifier({id})"
    | .string s => s!"String({s})"
    | .integer i => s!"Integer({i})"
    | .eof => "Eof"

inductive Error where
  | unrecognizedChar (c : Char)
  | malformedAtom (lexeme : ByteSlice)
  | unterminatedString (opening : Nat)
  | invalidEscape (lexeme : ByteSlice)
  | unterminatedEscape (lexeme : ByteSlice)
  deriving BEq

instance : ToString Error where
  toString err :=
    match err with
    | .unrecognizedChar c => s!"UnrecognizedChar({c})"
    | .malformedAtom lexeme => s!"MalformedAtom({lexeme})"
    | .unterminatedString pos => s!"UnterminatedString({pos})"
    | .invalidEscape lexeme => s!"InvalidEscape({lexeme})"
    | .unterminatedEscape lexeme => s!"UnterminatedEscape({lexeme})"

namespace Atom

@[inline]
def isGatherByte : UInt8 → Bool :=
  Combinator.either UInt8.isAlphanum (byteInString "\"_-")

@[inline]
def gatherAtom (l : Cursor) : Option (ByteSlice × Cursor) :=
  let pastEnd := l.advanceWhileByte isGatherByte
  let len := pastEnd.index - l.index
  (len != 0).then λ () => l.take len

@[inline]
def toToken? (start : UInt8) (lexeme : ByteSlice) : Option Token :=
  if Decimal.isIntStartByte start then -- XXX guard
    if Decimal.isValidInt lexeme then some (.integer (Decimal.parseInt lexeme)) else none
  else
    if CIdentifier.isValid lexeme then some (.identifier lexeme) else none

def parse (start : UInt8) (l : Cursor) : Except Error (Token × Cursor) :=
  match gatherAtom l with -- XXX ok_or_else bind ok_or_else
  | none => throw (.unrecognizedChar start)
  | some (lexeme, pastEnd) =>
    match toToken? start lexeme with
    | some token => pure (token, pastEnd)
    | none => throw (.malformedAtom lexeme)

end Atom

partial def skipTrivia (l : Cursor) : Cursor :=
  let l := if l.lookingAtChar ';' then l.skipToColumn1 else l
  let l := l.skipWhitespace
  if l.lookingAtChar ';' then skipTrivia l else l

def parseString (l : Cursor) : Except Error (Token × Cursor) := do
  let endCursor := l.advance.advanceWhileByte (· != '"')
  if endCursor.atEnd then -- XXX guard
    throw (.unterminatedString l.index)
  else
    let l := l.advance
    let (lexeme, _) := l.take (endCursor.index - l.index)
    pure (.string lexeme, endCursor.advance)

def nextToken (l : Cursor) : Except Error (Token × Cursor) := do
  let l := skipTrivia l
  let some c := l.front? | return (.eof, l)
  let asChar : Char := c
  match asChar with
  | '(' => pure (.leftParen, l.advance)
  | ')' => pure (.rightParen, l.advance)
  | '"' => parseString l
  | _ => Atom.parse c l

end SExpr
