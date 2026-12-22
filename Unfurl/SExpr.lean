module

import Unfurl.Core
import Base.Combinator
import Base.Bool
import Base.Option

namespace SExpr

inductive Token where
  | leftParen
  | rightParen
  | identifier (ident : ByteSlice)
  | string (s : ByteSlice)
  | integer (i : Int)
  | unsigned (n : Nat)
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
    | .unsigned n => s!"Unsigned({n})"
    | .eof => "Eof"

inductive Error where
  | unrecognizedChar (c : Char)
  | malformedCharacter (byte : UInt8)
  | malformedAtom (lexeme : ByteSlice)
  | malformedUnsigned (lexeme : ByteSlice)
  | unterminatedString (opening : Nat)
  | invalidEscape (lexeme : ByteSlice)
  | unterminatedEscape (lexeme : ByteSlice)
  deriving BEq

def Error.ofEscape (err : Escape.Error) : Error :=
  match err with
  | .invalid lexeme => .invalidEscape lexeme
  | .unterminated lexeme => .unterminatedEscape lexeme

instance : ToString Error where
  toString err :=
    match err with
    | .unrecognizedChar c => s!"UnrecognizedChar({c})"
    | .malformedCharacter byte => s!"MalformedCharacter(0x{String.ofList (Nat.toDigits 16 byte.toNat)})"
    | .malformedAtom lexeme => s!"MalformedAtom({lexeme})"
    | .malformedUnsigned lexeme => s!"MalformedUnsigned({lexeme})"
    | .unterminatedString pos => s!"UnterminatedString({pos})"
    | .invalidEscape lexeme => s!"InvalidEscape({lexeme})"
    | .unterminatedEscape lexeme => s!"UnterminatedEscape({lexeme})"

namespace Atom

-- proof that it starts on a quote ? termination proof ?
partial def gatherString (cursor : Cursor) : Except Error (ByteSlice × Cursor) := do
  let rec gotoClosingQuote (cursor : Cursor) : Option Cursor :=
    match Char.ofUInt8 <$> cursor.front? with
    | none | some '\n' => none
    | some '"' => some cursor
    | some '\\' =>
      if cursor.peekingAtChar '\n' then none
      else gotoClosingQuote cursor.advance.advance
    | some _ => gotoClosingQuote cursor.advance
  let some closingQuote := gotoClosingQuote cursor.advance | throw (.unterminatedString cursor.index)
  pure (cursor.advance.sliceTo closingQuote, closingQuote.advance)

partial def validateString (s : ByteSlice) : Except Error Unit := do
  if s.isEmpty then return ()
  if h : s.front? = some '\\'.toUInt8 then
    let (_, rest) ← Escape.parse s h |>.mapError Error.ofEscape
    validateString rest
  else
    validateString s.popFront

-- todo: proof that it starts on a quote
def parseString (cursor : Cursor) : Except Error (Token × Cursor) := do
  let (lexeme, pastEnd) ← gatherString cursor
  let () ← validateString lexeme
  pure (.string lexeme, pastEnd)

@[inline]
def isWordByte : UInt8 → Bool :=
  Combinator.either UInt8.isAlphanum (byteInString "_-")

@[inline]
def isStartByte : UInt8 → Bool :=
  Combinator.either isWordByte (· == '"')

@[inline]
def isSeparatorByte : UInt8 → Bool :=
  Combinator.either UInt8.isWhitespace (byteInString "();")

@[inline]
def gatherWord (cursor : Cursor) : ByteSlice × Cursor :=
  let pastEnd := cursor.advanceWhileByte isWordByte
  (cursor.sliceTo pastEnd, pastEnd)

def wordToToken (lexeme : ByteSlice) : Except Error Token :=
  let token? :=
    if lexeme.front?.any Numeral.isIntStartByte then
      Numeral.isValidInt lexeme
        |>.then λ () => Token.integer <| Numeral.parseInt lexeme
    else
      CIdentifier.isValid lexeme
        |>.thenSome (.identifier lexeme)
  token?.okOr (.malformedAtom lexeme)

def parseWord (cursor : Cursor) : Except Error (Token × Cursor) := do
  let (lexeme, pastEnd) := gatherWord cursor
  let token ← wordToToken lexeme
  pure (token, pastEnd)

def parseStringOrWord (cursor : Cursor) : Except Error (Token × Cursor) :=
  if cursor.lookingAtChar '"' then parseString cursor else parseWord cursor

def parse (cursor : Cursor) : Except Error (Token × Cursor) := do
  let (token, pastEnd) ← parseStringOrWord cursor
  if pastEnd.front?.all isSeparatorByte then
    pure (token, pastEnd)
  else
    throw (.malformedAtom (cursor.sliceTo pastEnd.advance))

end Atom

partial def skipTrivia (cursor : Cursor) : Cursor :=
  let cursor := cursor.skipWhitespace
  if cursor.lookingAtChar ';' then skipTrivia cursor.skipLine else cursor

def nextToken (cursor : Cursor) : Except Error (Token × Cursor) := do
  let cursor := skipTrivia cursor
  let some c := cursor.front? | return (.eof, cursor)
  match (c : Char) with
  | '(' => pure (.leftParen, cursor.advance)
  | ')' => pure (.rightParen, cursor.advance)
  | _ =>
    if Atom.isStartByte c then Atom.parse cursor
    else throw <| cursor.frontAsUnicode?.elim (.malformedCharacter c) .unrecognizedChar

end SExpr
