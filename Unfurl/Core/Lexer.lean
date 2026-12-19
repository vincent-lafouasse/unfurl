module

public import Unfurl.Core.ByteSlice
public import Unfurl.Core.Ascii

public structure Lexer where
  source : ByteSlice
  index : Nat
  deriving BEq

namespace Lexer

public def new (source : ByteSlice) : Lexer := { source, index := 0 }

variable (l : Lexer)

public def eof : Bool := l.index >= l.source.size

public def advance : Lexer := if l.eof then l else { l with index := l.index + 1 }

public partial def skip (l : Lexer) (n : Nat) : Lexer :=
  if n == 0 then l else l.advance.skip (n - 1)

public def take (l : Lexer) (n : Nat) : Lexer × ByteSlice :=
  (l.skip n, l.source.slice (l.index) (l.index + n))

public def get? : Option UInt8 := l.source.get? l.index

public def lookingAtString (l : Lexer) (s : String.Slice) : Bool :=
  (l.source.slice l.index).startsWith s

public def peekingAtString (l : Lexer) (s : String.Slice) : Bool :=
  l.advance.lookingAtString s

public def lookingAtChar (l : Lexer) (c : Char) : Bool :=
  l.get?.filter (λ x => x == c) |>.isSome

public def peekingAtChar (l : Lexer) (c : Char) : Bool :=
  l.advance.lookingAtChar c

public def peek? : Option UInt8 := l.advance.get?

public partial def advanceWhile (l : Lexer) (pred : Lexer → Bool) :=
  if not l.eof && pred l then l.advance.advanceWhile pred else l

public def advanceWhile' (l : Lexer) (pred : UInt8 → Bool) :=
  l.advanceWhile (λ l => l.get?.filter pred |>.isSome)

public def skipWhitespace (l : Lexer) := l.advanceWhile' UInt8.isWhiteSpace

public def skipToColumn1 (l : Lexer) := l.advanceWhile' (λ c => c != '\n')

end Lexer
