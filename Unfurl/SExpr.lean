module

import Unfurl.Core

namespace SExpr

-- dot notation on Lexer only finds SExpr.Lexer.* when SExpr is open
open SExpr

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

def charInGatherSet : UInt8 → Bool :=
  Combinator.either UInt8.isAlphanum (byteInString "\"_-")

def gatherAtom (l : Lexer) : Option (Lexer × ByteSlice) :=
  let pastEndLexer := l.advanceWhile' charInGatherSet
  let len := pastEndLexer.index - l.index
  if len == 0 then none else l.take len

def isIntStart (c : UInt8) :=
  UInt8.isDigit c || c == '-'.toUInt8

def parse (l : Lexer) (start : UInt8) : Except LexError (Lexer × Token) :=
  match gatherAtom l with
  | .none => throw (.unrecognizedChar start)
  | .some (pastEndLexer, lexeme) =>
    if isIntStart start then
      (if Decimal.isValidInt lexeme then pure (pastEndLexer, .integer (Decimal.parseInt lexeme))
      else throw (.malformedAtom lexeme))
    else
      (if CIdentifier.isValidIdentifier lexeme then pure (pastEndLexer, .identifier lexeme)
      else throw (.malformedAtom lexeme))

end Atom

namespace Lexer

partial def skipTrivia (l : Lexer) : Lexer :=
  let l := if l.lookingAtChar ';' then l.skipToColumn1 else l
  let l := l.skipWhitespace
  if l.lookingAtChar ';' then skipTrivia l else l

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
