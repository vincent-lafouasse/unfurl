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

def get? : Option UInt8 := l.source.get? l.index

def peek? : Option UInt8 := l.advance.get?

partial def advanceWhile (l : Lexer) (pred : UInt8 → Bool) :=
  match l.get?.filter pred with
  | .some _ => l.advance.advanceWhile pred
  | .none => l

partial def skip (l : Lexer) (n : Nat) : Lexer :=
  if n == 0 then l else l.advance.skip (n - 1)

def take (l : Lexer) (n : Nat) : Lexer × ByteSlice :=
  (l.skip n, l.source.slice (l.index) (l.index + n))

end Lexer

inductive Token where
  | lParen
  | rParen
  | identifier (ident : String.Slice)
  | identifier' (ident : ByteSlice)
  | string (s : String.Slice)
  | integer (i : Int)
  | eof
  deriving BEq

instance : ToString Token where
  toString tok :=
    match tok with
    | .lParen => "Lparen"
    | .rParen => "Rparen"
    | .identifier id => s!"Identifier({id})"
    | .identifier' id => s!"Identifier({id})"
    | .string s => s!"String({s})"
    | .integer i => s!"Integer({i})"
    | .eof => "Eof"

inductive LexError where
  | unrecognizedChar (c : Char)
  | malformedAtom (lexeme : String.Slice)
  | malformedAtom' (lexeme : ByteSlice)
  deriving BEq

instance : ToString LexError where
  toString err :=
    match err with
    | .unrecognizedChar c => s!"UnrecognizedChar({c})"
    | .malformedAtom lexeme => s!"MalformedAtom({lexeme})"
    | .malformedAtom' lexeme => s!"MalformedAtom({lexeme})"

namespace Atom

def byteInString (s : String.Slice) (b : UInt8) : Bool :=
  s.bytes.find? (λ x => x == b) |>.isSome

def charInGatherSet : UInt8 → Bool :=
  either UInt8.isAlphanum (byteInString "\"_-")

def gatherAtom (l : Lexer) : Option (Lexer × ByteSlice) :=
  let pastEndLexer := l.advanceWhile charInGatherSet
  let len := pastEndLexer.index - l.index
  if len == 0 then none else l.take len

def charInIdentStartSet :=
  either UInt8.isAlpha (λ c => c == '_')

def charInIdentSet :=
  either charInIdentStartSet UInt8.isDigit

def isValidIdentifier (s : ByteSlice) : Bool :=
  let startOk := s.front?.filter charInIdentStartSet |>.isSome
  let restOk := s.foldl (λ acc b => acc && charInIdentSet b) true
  startOk && restOk

def parse (l : Lexer) (start : UInt8) : Except LexError (Lexer × Token) :=
  match gatherAtom l with
  | .none => throw (.unrecognizedChar start)
  | .some (pastEndLexer, lexeme) =>
    if isValidIdentifier lexeme
    then pure (pastEndLexer, .identifier' lexeme)
    else throw (.malformedAtom' lexeme)

end Atom

def atomC? (c : Char) : Bool :=
  match c with
  | '-' | '_' | '"' => true
  | _ => c.isAlphanum

partial def iter (input : String.Slice) (len : Nat) : Option String.Slice :=
  let maybeC : Option Char := (input.drop len).front?
  let maybeC := Option.filter atomC? maybeC
  match maybeC with
  | .none => pure (input.take len)
  | .some _ => iter input (len + 1)

def gatherAtom (input : String.Slice) : Option String.Slice :=
  iter input 0 |> Option.filter λ s => not (String.Slice.isEmpty s)

def identStartC? (c : Char) : Bool :=
  (c == '_') || c.isAlpha

def identBodyC? (c : Char) : Bool :=
  identStartC? c || c.isDigit

def goodIdent? (s : String.Slice) : Bool :=
  match s.front? with
  | .none => false
  | .some _ => s.all identBodyC?

def parseAtom (input : String.Slice) (start : Char) : Except LexError (Token × String.Slice) :=
  match gatherAtom input with
  | .none => throw (.unrecognizedChar start)
  | .some s =>
    pure s >>= λ s =>
      if goodIdent? s then pure (.identifier s, input.drop s.length) -- length is deprecated somehow
      else throw (.malformedAtom s)

def Lexer.skipWhitespace (l : Lexer) := l.advanceWhile UInt8.isWhiteSpace

def Lexer.skipTrivia (l : Lexer) : Lexer := l.skipWhitespace

def Lexer.nextToken' (l : Lexer) : Except LexError (Lexer × Token) := do
  let l := l.skipTrivia
  let some c := l.get? | return (l, .eof)
  let c_coe : Char := c
  match c_coe with
  | '(' => pure (l.advance, .lParen)
  | ')' => pure (l.advance, .rParen)
  | _ => Atom.parse l c

def nextToken (input : String.Slice) : Except LexError (Token × String.Slice) := do
  let input := input.dropWhile Char.isWhitespace
  let c ←
    match input.front? with
    | .some c =>
      pure c
    | .none =>
      return (.eof, input)
  match c with
  | '(' =>
    pure (.lParen, input.drop 1)
  | ')' =>
    pure (.rParen, input.drop 1)
  | _ =>
    parseAtom input c

end SExpr
