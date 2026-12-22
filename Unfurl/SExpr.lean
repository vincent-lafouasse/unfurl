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
partial def gatherString (l : Cursor) : Except Error (ByteSlice × Cursor) := do
  let rec gotoClosingQuote (l : Cursor) : Option Cursor := do
    if l.atEnd then none
    if l.lookingAtChar '"' then return l
    if l.lookingAtChar '\n' then none
    if l.lookingAtString "\\\n" then none
    if l.lookingAtChar '\\'
    then gotoClosingQuote l.advance.advance
    else gotoClosingQuote l.advance
  let some endCursor := gotoClosingQuote l.advance | throw (.unterminatedString l.index)
  let l := l.advance
  let (lexeme, _) := l.take (endCursor.index - l.index)
  pure (lexeme, endCursor.advance)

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
def parseString (l : Cursor) : Except Error (Token × Cursor) := do
  let (lexeme, endCursor) ← gatherString l
  let () ← validateString lexeme
  pure (.string lexeme, endCursor)

@[inline]
def isWordByte : UInt8 → Bool :=
  Combinator.either UInt8.isAlphanum (byteInString "_-'")

@[inline]
def isSeparatorByte : UInt8 → Bool :=
  Combinator.either UInt8.isWhitespace (byteInString "();")

@[inline]
def gatherWord (l : Cursor) : Option (ByteSlice × Cursor) :=
  let pastEnd := l.advanceWhileByte isWordByte
  let len := pastEnd.index - l.index
  (len != 0).then λ () => l.take len

def wordToToken (start : UInt8) (lexeme : ByteSlice) : Except Error Token :=
  if Numeral.isUnsigned lexeme then
    Numeral.parseUnsigned lexeme
      |>.map .unsigned
      |>.mapError .malformedUnsigned
  else if Numeral.isIntStartByte start then
    Numeral.isValidInt lexeme
      |>.then (λ () => Token.integer <| Numeral.parseInt lexeme)
      |>.okOr (.malformedAtom lexeme)
  else
    CIdentifier.isValid lexeme
      |>.thenSome (.identifier lexeme)
      |>.okOr (.malformedAtom lexeme)

def parseWord (l : Cursor) (h : l.front?.isSome) : Except Error (Token × Cursor) := do
  let start := l.front?.get h
  let some (lexeme, pastEnd) := gatherWord l |
    throw <| l.frontAsUnicode?.elim (.malformedCharacter start) .unrecognizedChar
  let token ← wordToToken start lexeme
  pure (token, pastEnd)

def parseToken (l : Cursor) (h : l.front?.isSome) : Except Error (Token × Cursor) :=
  if l.lookingAtChar '"' then parseString l else parseWord l h

def parse (l : Cursor) (h : l.front?.isSome) : Except Error (Token × Cursor) := do
  let (token, pastEnd) ← parseToken l h
  let some nextChar := pastEnd.front? | return (token, pastEnd)
  if isSeparatorByte nextChar then
    pure (token, pastEnd)
  else
    let len := 1 + pastEnd.index - l.index
    let badLexeme := l.take len |>.fst
    throw (.malformedAtom badLexeme)

end Atom

partial def skipTrivia (l : Cursor) : Cursor :=
  let l := if l.lookingAtChar ';' then l.skipToColumn1 else l
  let l := l.skipWhitespace
  if l.lookingAtChar ';' then skipTrivia l else l

def nextToken (l : Cursor) : Except Error (Token × Cursor) := do
  let l := skipTrivia l
  let some ⟨c, h⟩ := l.front?.attach | return (.eof, l)
  let h : l.front?.isSome := Option.isSome_of_eq_some h
  match (c : Char) with
  | '(' => pure (.leftParen, l.advance)
  | ')' => pure (.rightParen, l.advance)
  | _ => Atom.parse l h

end SExpr
