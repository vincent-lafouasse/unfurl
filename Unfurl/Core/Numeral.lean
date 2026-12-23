module

public import Unfurl.Core.ByteSlice
public import Unfurl.Core.Ascii

import Base.Bool
import Base.Combinator

namespace Numeral

def parseNat? (s : ByteSlice) : Option Nat :=
  let badLeadingZero := s.size > 1 && s.startsWith "0"
  let allDigits := s.all UInt8.isDigit
  let valid := s.size != 0 && allDigits && not badLeadingZero
  let fromAscii (c : UInt8) : Nat := (c - '0'.toUInt8).toNat
  valid |>.then λ () => s.foldl (λ acc byte => 10 * acc + fromAscii byte) 0

public def parseInt? (s : ByteSlice) : Option Int :=
  if s.isString "-0" then none
  else if s.startsWith "-" then parseNat? s.popFront |>.map (- ·)
  else parseNat? s |>.map (↑·)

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
