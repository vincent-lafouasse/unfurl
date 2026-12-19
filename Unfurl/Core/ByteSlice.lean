module

public import Std.Data.ByteSlice

public import Unfurl.Core.Ascii
import Unfurl.Core.String
import Unfurl.Core.Combinator

namespace ByteSlice

public def isEmpty (s : ByteSlice) : Bool :=
  s.start == s.stop

public def pop (s : ByteSlice) :=
  ByteSlice.slice s 0 (s.size - 1)

public def popFront (s : ByteSlice) :=
  ByteSlice.slice s 1

-- XXX Option.guardLazy; ByteSlice.getElem
public def get? (s : ByteSlice) (i : Nat) : Option UInt8 :=
  if i >= s.size then none else s.get! i

public def front? (s : ByteSlice) :=
  s.get? 0

public partial def foldl {α : Type u} (f : α → UInt8 → α) (init : α) (s : ByteSlice) : α :=
  match s.front? with
  | none => init
  | some b => foldl f (f init b) s.popFront

-- XXX HOrElse
public partial def any (s : ByteSlice) (pred : UInt8 → Bool) : Bool :=
  match s.front? with
  | none => false
  | some b => if pred b then true else s.popFront.any pred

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

public def startsWith (s : ByteSlice) (str : String.Slice) : Bool :=
  match s.coTraverse str with
  | some ⟨some _, none⟩ | none => true
  | _ => false

public def isString (s : ByteSlice) (str : String.Slice) : Bool :=
  s.coTraverse str |>.isNone

public instance : ToString ByteSlice where
  toString s := foldl (λ acc byte => acc.push byte) "" s

public instance : Coe ByteArray ByteSlice where
  coe := ByteArray.toByteSlice

end ByteSlice

public def ByteArray.contains (a : ByteArray) (b : UInt8) : Bool :=
  a.toByteSlice.any (· == b)

public def ByteArray.ofString (str : String) : Option ByteArray :=
  if str.all (λ (c : Char) => c.toNat < 128) then some str.toUTF8 else none
