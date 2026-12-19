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
public def pop (s : ByteSlice) :=
  ByteSlice.slice s 0 (s.size - 1)

@[inline]
public def popFront (s : ByteSlice) :=
  ByteSlice.slice s 1

@[inline]
public def get? (s : ByteSlice) (i : Nat) : Option UInt8 :=
  Bool.then (i < s.size) λ () => s[i]!

@[inline]
public def front? (s : ByteSlice) :=
  s[0]?

public partial def foldl {α : Type u} (f : α → UInt8 → α) (init : α) (s : ByteSlice) : α :=
  (s.front?.map λ b => foldl f (f init b) s.popFront) |>.getD init

public partial def any (s : ByteSlice) (pred : UInt8 → Bool) : Bool :=
  s.front?.any λ b => pred b || s.popFront.any pred

@[inline]
public def all (s : ByteSlice) (pred : UInt8 → Bool) : Bool :=
  not <| s.any (Combinator.not pred)

structure TraversalRemainder where
  bytes : Option ByteSlice
  string : Option String.Slice

private partial def coTraverse (s : ByteSlice) (str : String.Slice) : Option TraversalRemainder :=
  match s.front?, str.front? with
  | none, none => none
  | none, some _ => some ⟨none, some str⟩
  | some _, none => some ⟨some s, none⟩
  | some b, some c =>
    if c == b
    then s.popFront.coTraverse str.popFront
    else some ⟨some s, some str⟩

@[inline]
public def startsWith (s : ByteSlice) (str : String.Slice) : Bool :=
  match s.coTraverse str with
  | some ⟨some _, none⟩ | none => true
  | _ => false

@[inline]
public def isString (s : ByteSlice) (str : String.Slice) : Bool :=
  s.coTraverse str |>.isNone

public instance : ToString ByteSlice where
  toString s := foldl (λ acc byte => acc.push byte) "" s

public instance : Coe ByteArray ByteSlice where
  coe := ByteArray.toByteSlice

end ByteSlice

@[inline]
public def ByteArray.contains (a : ByteArray) (b : UInt8) : Bool :=
  a.toByteSlice.any (· == b)

public def ByteArray.ofString (str : String) : Option ByteArray :=
  if str.all (λ (c : Char) => c.toNat < 128) then some str.toUTF8 else none
