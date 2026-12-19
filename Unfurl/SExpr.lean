module

import Unfurl.Core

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

def isGatherByte : UInt8 → Bool :=
  Combinator.either UInt8.isAlphanum (byteInString "\"_-")

def gatherAtom (l : Cursor) : Option (Cursor × ByteSlice) :=
  let pastEnd := l.advanceWhileByte isGatherByte
  let len := pastEnd.index - l.index
  if len == 0 then none else l.take len

def isIntStartByte (c : UInt8) :=
  UInt8.isDigit c || c == '-'.toUInt8

def toToken? (start : UInt8) (lexeme : ByteSlice) : Option Token :=
  if isIntStartByte start then
    if Decimal.isValidInt lexeme then some (.integer (Decimal.parseInt lexeme)) else none
  else
    if CIdentifier.isValid lexeme then some (.identifier lexeme) else none

def parse (l : Cursor) (start : UInt8) : Except Error (Cursor × Token) :=
  match gatherAtom l with
  | none => throw (.unrecognizedChar start)
  | some (pastEnd, lexeme) =>
    match toToken? start lexeme with
    | some token => pure (pastEnd, token)
    | none => throw (.malformedAtom lexeme)

end Atom

partial def skipTrivia (l : Cursor) : Cursor :=
  let l := if l.lookingAtChar ';' then l.skipToColumn1 else l
  let l := l.skipWhitespace
  if l.lookingAtChar ';' then skipTrivia l else l

def parseString (l : Cursor) : Except Error (Cursor × Token) := do
  let endCursor := l.advance.advanceWhileByte (λ c => c != '"')
  if endCursor.atEnd then throw (.unterminatedString l.index) else
    let l := l.advance
    let (_, lexeme) := l.take (endCursor.index - l.index)
    pure (endCursor.advance, .string lexeme)

def nextToken (l : Cursor) : Except Error (Cursor × Token) := do
  let l := skipTrivia l
  let some c := l.get? | return (l, .eof)
  let asChar : Char := c
  match asChar with
  | '(' => pure (l.advance, .leftParen)
  | ')' => pure (l.advance, .rightParen)
  | '"' => parseString l
  | _ => Atom.parse l c

end SExpr
