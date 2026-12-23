module

public import Unfurl.Core.ByteSlice
public import Unfurl.Core.Ascii

import Base.Bool
import Base.Combinator

namespace Numeral

public def isValidNat (s : ByteSlice) : Bool :=
  let badLeadingZero := s.size > 1 && s.startsWith "0"
  let allDigits := s.all UInt8.isDigit
  s.size != 0 && allDigits && not badLeadingZero

public def isValidInt (s : ByteSlice) : Bool :=
  s.front?.any λ c =>
    match (c : Char) with
    | '-' => not (s.isString "-0") && isValidNat s.popFront
    | _ => isValidNat s

@[inline]
public def parseNat (s : ByteSlice) : Nat :=
  let fromAscii (c : UInt8) : Nat := (c - '0'.toUInt8).toNat
  s.foldl (λ acc byte => 10 * acc + fromAscii byte) 0

@[inline]
public def parseInt (s : ByteSlice) : Int :=
  let (sign, s) := if s.startsWith "-" then (-1, s.popFront) else (1, s)
  sign * parseNat s

@[inline]
public def isIntStartByte : UInt8 → Bool :=
  Combinator.either UInt8.isDigit (· == '-')

def nibbleOfDecimalDigit? (x : UInt8) : Option UInt8 :=
  x.isDigit |>.thenSome (x - '0'.toUInt8)

def nibbleOfHexLetter? (x : UInt8) : Option UInt8 :=
  let x := x.toUpper
  ('A'.toUInt8 ≤ x && x ≤ 'F'.toUInt8) |>.thenSome (10 + x - 'A'.toUInt8)

@[inline]
public def nibbleOfHexDigit? (hexDigit : UInt8) : Option UInt8 :=
  nibbleOfDecimalDigit? hexDigit <|> nibbleOfHexLetter? hexDigit

@[inline]
public def hexDigitOfNibble (nibble : UInt8) : UInt8 :=
  let nibble := nibble &&& 0x0f
  if nibble < 10 then '0'.toUInt8 + nibble else 'a'.toUInt8 + nibble - 10

end Numeral
