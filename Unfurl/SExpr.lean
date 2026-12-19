module

import Std.Data.ByteSlice

namespace ByteSlice

def isEmpty (s : ByteSlice) : Bool :=
  s.start == s.stop

def get? (s : ByteSlice) (i : Nat) : Option UInt8 :=
  if i >= s.size then none else s.get! i

def front? (s : ByteSlice) := s.get? 0

partial def foldl {α : Type u} (f : α → UInt8 → α) (init : α) (s : ByteSlice) : α :=
  match s.front? with
  | .none => init
  | .some b => foldl f (f init b) (s.slice 1)

instance : ToString ByteSlice where
  toString s := foldl (λ acc byte => acc.push (Char.ofUInt8 byte)) "" s

end ByteSlice

instance : Coe UInt8 Char where
  coe := Char.ofUInt8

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
  match l.get?.map pred with
  | .some _ => l.advance.advanceWhile pred
  | .none => l

partial def skip (l : Lexer) (n : Nat) : Lexer :=
  if n == 0 then l else l.advance.skip (n - 1)

def take (l : Lexer) (n : Nat) : Lexer × ByteSlice :=
  (l.skip n, l.source.slice (l.index) (l.index + n))

end Lexer

def either {α : Type} (pred : α → Bool) (pred' : α → Bool) (a : α) :=
  pred a || pred' a

def UInt8.isWhiteSpace := Char.isWhitespace ∘ Char.ofUInt8

def UInt8.isDigit := Char.isDigit ∘ Char.ofUInt8

def UInt8.isLower := Char.isLower ∘ Char.ofUInt8

def UInt8.isUpper := Char.isUpper ∘ Char.ofUInt8

def UInt8.isAlpha := either isUpper isLower

def UInt8.isAlphanum := either isAlpha isDigit

inductive Token where
  | lParen
  | rParen
  | identifier (ident : String.Slice)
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
    | .string s => s!"String({s})"
    | .integer i => s!"Integer({i})"
    | .eof => "Eof"

inductive LexError where
  | unrecognizedChar (c : Char)
  | malformedAtom (lexeme : String.Slice)
  deriving BEq

instance : ToString LexError where
  toString err :=
    match err with
    | .unrecognizedChar c => s!"UnrecognizedChar({c})"
    | .malformedAtom lexeme => s!"MalformedAtom({lexeme})"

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
