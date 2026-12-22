module

public import Std.Data.ByteSlice

public import Base.Combinator
import Base.Bool
import Base.String

public import Unfurl.Core.Ascii

namespace ByteSlice

@[inline]
public def isEmpty (s : ByteSlice) : Bool :=
  s.start == s.stop

@[inline]
public def take (n : Nat) (s : ByteSlice) : ByteSlice :=
  s[*...n]

@[inline]
public def drop (n : Nat) (s : ByteSlice) : ByteSlice :=
  s[n...*]

@[inline]
public def pop (s : ByteSlice) : ByteSlice :=
  s.take (s.size - 1)

@[inline]
public def popFront (s : ByteSlice) : ByteSlice :=
  s.drop 1

@[inline]
public def get? (i : Nat) (s : ByteSlice) : Option UInt8 :=
  if h : i < s.size then some s[i] else none

@[inline]
public def front? (s : ByteSlice) : Option UInt8 :=
  s[0]?

public partial def foldl {α : Type u} (f : α → UInt8 → α) (init : α) (s : ByteSlice) : α :=
  (s.front?.map λ b => foldl f (f init b) s.popFront) |>.getD init

public partial def any (pred : UInt8 → Bool) (s : ByteSlice) : Bool :=
  s.front?.any λ b => pred b || s.popFront.any pred

@[inline]
public def all (pred : UInt8 → Bool) (s : ByteSlice) : Bool :=
  not <| s.any (Combinator.not pred)

structure TraversalRemainder where
  bytes : Option ByteSlice
  string : Option String.Slice

private partial def coTraverse (str : String.Slice) (s : ByteSlice) : Option TraversalRemainder :=
  match s.front?, str.front? with
  | none, none => none
  | none, some _ => some ⟨none, some str⟩
  | some _, none => some ⟨some s, none⟩
  | some b, some c =>
    if c == b
    then s.popFront.coTraverse str.popFront
    else some ⟨some s, some str⟩

@[inline]
public def startsWith (str : String.Slice) (s : ByteSlice) : Bool :=
  match s.coTraverse str with
  | some ⟨some _, none⟩ | none => true
  | _ => false

@[inline]
public def isString (str : String.Slice) (s : ByteSlice) : Bool :=
  s.coTraverse str |>.isNone

private partial def pushUnicode (acc : String) (s : ByteSlice) : String :=
  match s.front?, s.byteArray.utf8DecodeChar? s.start |>.filter (·.utf8Size ≤ s.size) with
  | none, _ => acc
  | some _, some c => pushUnicode (acc.push c) (s.drop c.utf8Size)
  | some byte, none => pushUnicode (acc.push byte) s.popFront

@[no_expose]
public instance : ToString ByteSlice where
  toString := pushUnicode ""

public instance : Coe ByteArray ByteSlice where
  coe := ByteArray.toByteSlice

end ByteSlice

@[inline]
public def ByteArray.contains (b : UInt8) (a : ByteArray) : Bool :=
  a.toByteSlice.any (· == b)

public def ByteArray.ofString (str : String) : Option ByteArray :=
  if str.all (λ (c : Char) => c.toNat < 128) then some str.toUTF8 else none
