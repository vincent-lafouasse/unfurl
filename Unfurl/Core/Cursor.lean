module

public import Unfurl.Core.ByteSlice
public import Unfurl.Core.Ascii

public structure Cursor where
  source : ByteSlice
  index : Nat
  deriving BEq

namespace Cursor

@[inline]
public def new (source : ByteSlice) : Cursor :=
  { source, index := 0 }

variable (l : Cursor)

@[inline]
public def atEnd : Bool :=
  l.index >= l.source.size

@[inline]
public def advance : Cursor :=
  if l.atEnd then l else { l with index := l.index + 1 }

public partial def skip (l : Cursor) (n : Nat) : Cursor :=
  if n == 0 then l else l.advance.skip (n - 1)

@[inline]
public def take (l : Cursor) (n : Nat) : ByteSlice × Cursor :=
  (l.source.slice (l.index) (l.index + n), l.skip n)

@[inline]
public def front? : Option UInt8 :=
  l.source[l.index]?

@[inline]
public def lookingAtString (l : Cursor) (s : String.Slice) : Bool :=
  (l.source.slice l.index).startsWith s

@[inline]
public def peekingAtString (l : Cursor) (s : String.Slice) : Bool :=
  l.advance.lookingAtString s

@[inline]
public def any (l : Cursor) (pred : UInt8 → Bool) : Bool :=
  l.front?.filter pred |>.isSome

@[inline]
public def lookingAtChar (l : Cursor) (c : Char) : Bool :=
  l.any (· == c)

@[inline]
public def peekingAtChar (l : Cursor) (c : Char) : Bool :=
  l.advance.lookingAtChar c

@[inline]
public def peek? : Option UInt8 :=
  l.advance.front?

public partial def advanceWhile (l : Cursor) (pred : Cursor → Bool) :=
  if not l.atEnd && pred l then l.advance.advanceWhile pred else l

@[inline]
public def advanceWhileByte (l : Cursor) (pred : UInt8 → Bool) :=
  l.advanceWhile (·.any pred)

@[inline]
public def skipWhitespace (l : Cursor) :=
  l.advanceWhileByte UInt8.isWhitespace

@[inline]
public def skipToColumn1 (l : Cursor) :=
  l.advanceWhileByte (· != '\n') |>.advance

end Cursor
