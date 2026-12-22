module

public import Unfurl.Core.ByteSlice
public import Unfurl.Core.Ascii

import Base.Combinator

namespace Numeral

public def isValidNat (s : ByteSlice) : Bool :=
  let badLeadingZero := s.size > 1 && s.startsWith "0"
  let allDigits := s.all UInt8.isDigit
  s.size != 0 && allDigits && not badLeadingZero

public def isValidInt (s : ByteSlice) : Bool :=
  match Char.ofUInt8 <$> s.front? with
  | none => false
  | some '-' => not (s.isString "-0") && isValidNat s.popFront
  | some _ => isValidNat s

-- ideally i would pass a proof that it's valid but error path should be
-- unreachable so it's fine
@[inline]
public def parseNat (s : ByteSlice) : Nat :=
  let fromAscii (c : UInt8) : Nat := (c - '0'.toUInt8).toNat
  ByteSlice.foldl (λ acc byte => 10 * acc + fromAscii byte) 0 s

@[inline]
public def parseInt (s : ByteSlice) : Int :=
  let (sign, s) := if s.startsWith "-" then (-1, s.popFront) else (1, s)
  sign * parseNat s

@[inline]
public def isIntStartByte : UInt8 → Bool :=
  Combinator.either UInt8.isDigit (· == '-')

end Numeral
