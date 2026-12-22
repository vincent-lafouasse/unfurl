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

public def skip (n : Nat) (l : Cursor) : Cursor :=
  match n with
  | 0 => l
  | n + 1 => l.advance.skip n

@[inline]
public def take (n : Nat) (l : Cursor) : ByteSlice × Cursor :=
  (l.source.slice (l.index) (l.index + n), l.skip n)

@[inline]
public def front? : Option UInt8 :=
  l.source[l.index]?

@[inline]
public def lookingAtString (s : String.Slice) (l : Cursor) : Bool :=
  (l.source.slice l.index).startsWith s

@[inline]
public def peekingAtString (s : String.Slice) (l : Cursor) : Bool :=
  l.advance.lookingAtString s

@[inline]
public def any (pred : UInt8 → Bool) (l : Cursor) : Bool :=
  l.front?.filter pred |>.isSome

@[inline]
public def lookingAtChar (c : Char) (l : Cursor) : Bool :=
  l.any (· == c)

@[inline]
public def peekingAtChar (c : Char) (l : Cursor) : Bool :=
  l.advance.lookingAtChar c

@[inline]
public def peek? : Option UInt8 :=
  l.advance.front?

public partial def advanceWhile (pred : Cursor → Bool) (l : Cursor) :=
  if not l.atEnd && pred l then l.advance.advanceWhile pred else l

@[inline]
public def advanceWhileByte (pred : UInt8 → Bool) (l : Cursor) :=
  l.advanceWhile (·.any pred)

@[inline]
public def skipWhitespace (l : Cursor) :=
  l.advanceWhileByte UInt8.isWhitespace

@[inline]
public def skipToColumn1 (l : Cursor) :=
  l.advanceWhileByte (· != '\n') |>.advance

@[inline]
public def frontAsUnicode? (l : Cursor) : Option Char :=
  l.source.byteArray.utf8DecodeChar? (l.source.start + l.index)

end Cursor
