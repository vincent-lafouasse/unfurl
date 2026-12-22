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

def transmuteEscapeError (err : Escape.Error) : Error :=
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
  let rec gotoClosingQuote (cursor : Cursor) : Option Cursor := do
    if cursor.atEnd then none
    if cursor.lookingAtChar '"' then return cursor
    if cursor.lookingAtChar '\n' then none
    if cursor.lookingAtString "\\\n" then none
    if cursor.lookingAtChar '\\'
    then gotoClosingQuote cursor.advance.advance
    else gotoClosingQuote cursor.advance
  let some closingQuote := gotoClosingQuote cursor.advance | throw (.unterminatedString cursor.index)
  let cursor := cursor.advance
  let (lexeme, _) := cursor.take (closingQuote.index - cursor.index)
  pure (lexeme, closingQuote.advance)

partial def validateString (lexeme : ByteSlice) : Except Error Unit := do
  let some ⟨c, h⟩ := lexeme.front?.attach | return ()
  if h' : c == '\\'.toUInt8 then
    have h : lexeme.front? = some '\\'.toUInt8 := by
      rw [beq_iff_eq] at h'
      rw [h'] at h
      exact h
    match Escape.parse lexeme h with
    | .ok (_, lexeme) => validateString lexeme
    | .error err => throw (transmuteEscapeError err)
  else
    validateString lexeme.popFront

-- todo: proof that it starts on a quote
def parseString (cursor : Cursor) : Except Error (Token × Cursor) := do
  let (lexeme, pastEnd) ← gatherString cursor
  let () ← validateString lexeme
  pure (.string lexeme, pastEnd)

@[inline]
def isWordByte : UInt8 → Bool :=
  Combinator.either UInt8.isAlphanum (byteInString "_-")

@[inline]
def isSeparatorByte : UInt8 → Bool :=
  Combinator.either UInt8.isWhitespace (byteInString "();")

@[inline]
def gatherWord (cursor : Cursor) : Option (ByteSlice × Cursor) :=
  let pastEnd := cursor.advanceWhileByte isWordByte
  let len := pastEnd.index - cursor.index
  (len != 0).then λ () => cursor.take len

def wordToToken (start : UInt8) (lexeme : ByteSlice) : Except Error Token :=
  let token? :=
    if Numeral.isIntStartByte start then
      Numeral.isValidInt lexeme
        |>.then λ () => Token.integer <| Numeral.parseInt lexeme
    else
      CIdentifier.isValid lexeme
        |>.thenSome (.identifier lexeme)
  token?.okOr (.malformedAtom lexeme)

def parseWord (cursor : Cursor) (h : cursor.front?.isSome) : Except Error (Token × Cursor) := do
  let start := cursor.front?.get h
  let some (lexeme, pastEnd) := gatherWord cursor |
    throw <| cursor.frontAsUnicode?.elim (.malformedCharacter start) .unrecognizedChar
  let token ← wordToToken start lexeme
  pure (token, pastEnd)

def parseToken (cursor : Cursor) (h : cursor.front?.isSome) : Except Error (Token × Cursor) :=
  if cursor.lookingAtChar '"' then parseString cursor else parseWord cursor h

def parse (cursor : Cursor) (h : cursor.front?.isSome) : Except Error (Token × Cursor) := do
  let (token, pastEnd) ← parseToken cursor h
  let some nextChar := pastEnd.front? | return (token, pastEnd)
  if isSeparatorByte nextChar then
    pure (token, pastEnd)
  else
    let len := 1 + pastEnd.index - cursor.index
    let badLexeme := cursor.take len |>.fst
    throw (.malformedAtom badLexeme)

end Atom

partial def skipTrivia (cursor : Cursor) : Cursor :=
  let cursor := if cursor.lookingAtChar ';' then cursor.skipLine else cursor
  let cursor := cursor.skipWhitespace
  if cursor.lookingAtChar ';' then skipTrivia cursor else cursor

def nextToken (cursor : Cursor) : Except Error (Token × Cursor) := do
  let cursor := skipTrivia cursor
  let some ⟨c, h⟩ := cursor.front?.attach | return (.eof, cursor)
  let h : cursor.front?.isSome := Option.isSome_of_eq_some h
  match (c : Char) with
  | '(' => pure (.leftParen, cursor.advance)
  | ')' => pure (.rightParen, cursor.advance)
  | _ => Atom.parse cursor h

end SExpr
