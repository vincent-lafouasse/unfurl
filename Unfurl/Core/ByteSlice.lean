module

public import Std.Data.ByteSlice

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

public instance : ToString ByteSlice where
  toString s := foldl (λ acc byte => acc.push (Char.ofUInt8 byte)) "" s

end ByteSlice
