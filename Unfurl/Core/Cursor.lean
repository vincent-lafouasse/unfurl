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

@[inline]
public def atEnd (cursor : Cursor) : Bool :=
  cursor.index >= cursor.source.size

@[inline]
public def advance (cursor : Cursor) : Cursor :=
  if cursor.atEnd then cursor else { cursor with index := cursor.index + 1 }

public def skip (n : Nat) (cursor : Cursor) : Cursor :=
  match n with
  | 0 => cursor
  | n + 1 => cursor.advance.skip n

@[inline]
public def take (n : Nat) (cursor : Cursor) : ByteSlice × Cursor :=
  (cursor.source.slice (cursor.index) (cursor.index + n), cursor.skip n)

@[inline]
public def sliceTo (cursor : Cursor) (stop : Cursor) : ByteSlice :=
  cursor.source.slice cursor.index stop.index

@[inline]
public def front? (cursor : Cursor) : Option UInt8 :=
  cursor.source[cursor.index]?

@[inline]
public def lookingAtString (s : String.Slice) (cursor : Cursor) : Bool :=
  (cursor.source.slice cursor.index).startsWith s

@[inline]
public def peekingAtString (s : String.Slice) (cursor : Cursor) : Bool :=
  cursor.advance.lookingAtString s

@[inline]
public def frontSatisfies (pred : UInt8 → Bool) (cursor : Cursor) : Bool :=
  cursor.front?.filter pred |>.isSome

@[inline]
public def lookingAtChar (c : Char) (cursor : Cursor) : Bool :=
  cursor.frontSatisfies (· == c)

@[inline]
public def peekingAtChar (c : Char) (cursor : Cursor) : Bool :=
  cursor.advance.lookingAtChar c

@[inline]
public def peek? (cursor : Cursor) : Option UInt8 :=
  cursor.advance.front?

public partial def advanceWhile (pred : Cursor → Bool) (cursor : Cursor) : Cursor :=
  if not cursor.atEnd && pred cursor then cursor.advance.advanceWhile pred else cursor

@[inline]
public def advanceWhileByte (pred : UInt8 → Bool) (cursor : Cursor) : Cursor :=
  cursor.advanceWhile (·.frontSatisfies pred)

@[inline]
public def skipWhitespace (cursor : Cursor) : Cursor :=
  cursor.advanceWhileByte UInt8.isWhitespace

@[inline]
public def skipLine (cursor : Cursor) : Cursor :=
  cursor.advanceWhileByte (· != '\n') |>.advance

@[inline]
public def frontAsUnicode? (cursor : Cursor) : Option Char :=
  cursor.source.byteArray.utf8DecodeChar? (cursor.source.start + cursor.index)

end Cursor
