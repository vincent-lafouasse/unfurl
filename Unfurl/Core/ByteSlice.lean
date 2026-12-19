module

public import Std.Data.ByteSlice

def ByteArray.ofString (str : String) : Option ByteArray :=
  sorry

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

public instance : ToString ByteSlice where
  toString s := foldl (λ acc byte => acc.push (Char.ofUInt8 byte)) "" s

end ByteSlice
