module

public import Unfurl.Core.ByteSlice
public import Unfurl.Core.Ascii

import Unfurl.Core.Combinator

namespace Decimal

public def isValidNat (s : ByteSlice) : Bool :=
  let badLeadingZero := s.size > 1 && s.front? == some '0'.toUInt8
  let hasNonDigit := s.any (Combinator.not UInt8.isDigit)
  s.size != 0 && not (badLeadingZero || hasNonDigit)

public def isValidInt (s : ByteSlice) : Bool :=
  match s.front?.map Char.ofUInt8 with
  | none => false
  | some '-' => not (s.isString "-0") && isValidNat s.popFront
  | some _ => isValidNat s

-- ideally i would pass a proof that it's valid but error path should be
-- unreachable so it's fine
public def parseNat (s : ByteSlice) : Nat :=
  let fromAscii (c : UInt8) : Nat := (c - '0'.toUInt8).toNat
  ByteSlice.foldl (λ acc byte => 10 * acc + fromAscii byte) 0 s

public def parseInt (s : ByteSlice) : Int :=
  let (sign, s) := if s.front? == some '-'.toUInt8 then (-1, s.popFront) else (1, s)
  sign * parseNat s

public def isIntStartByte (c : UInt8) :=
  UInt8.isDigit c || c == '-'.toUInt8

end Decimal
