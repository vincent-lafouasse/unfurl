module

public import Std.Data.ByteSlice

import Unfurl.Core.Ascii

public def ByteArray.ofString (str : String) : Option ByteArray :=
  if str.all (λ (c : Char) => c.toNat < 128) then some str.toUTF8 else none

public def ByteArray.contains (a : ByteArray) (b : UInt8) : Bool :=
  a.findIdx? (λ x => x == b) |>.isSome

namespace ByteSlice

public def isEmpty (s : ByteSlice) : Bool :=
  s.start == s.stop

public def get? (s : ByteSlice) (i : Nat) : Option UInt8 :=
  if i >= s.size then none else s.get! i

public def front? (s : ByteSlice) := s.get? 0

public partial def foldl {α : Type u} (f : α → UInt8 → α) (init : α) (s : ByteSlice) : α :=
  match s.front? with
  | .none => init
  | .some b => foldl f (f init b) (s.slice 1)

public def any (s : ByteSlice) (pred : UInt8 → Bool) : Bool :=
  foldl (λ acc x => acc || pred x) false s

structure TraversalRemainder where
  bytes : Option ByteSlice
  string : Option String.Slice

private partial def coTraverse (s : ByteSlice) (str : String.Slice) : Option TraversalRemainder :=
  match s.front?, str.front? with
  | .none, .none => .none
  | .none, .some _ => some ⟨.none, .some str⟩
  | .some _, .none => some ⟨.some s, .none⟩
  | .some b, .some c =>
    if c == b
    then (s.slice 1).coTraverse (str.drop 1)
    else some ⟨.some s, .some str⟩

public partial def startsWith (s : ByteSlice) (str : String.Slice) : Bool :=
  if let some remainder := s.coTraverse str
  then remainder.bytes.isSome
  else false

public def isString (s : ByteSlice) (str : String.Slice) : Bool :=
  s.coTraverse str |>.isNone

public instance : ToString ByteSlice where
  toString s := foldl (λ acc byte => acc.push (Char.ofUInt8 byte)) "" s

end ByteSlice
