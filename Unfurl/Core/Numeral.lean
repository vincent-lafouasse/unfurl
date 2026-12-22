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

def inRange (range : Std.Rcc UInt8) : UInt8 → Bool :=
  Combinator.both (range.lower ≤ ·) (· ≤ range.upper)

def ascii0 :=
  '0'.toUInt8

def ascii9 :=
  '9'.toUInt8

def asciiA :=
  'A'.toUInt8

def asciiF :=
  'F'.toUInt8

def from09? x :=
  inRange (ascii0...=ascii9) x |>.thenSome (x - ascii0)

def toUpper (x : UInt8) :=
  x |> Char.ofUInt8 |> Char.toUpper |>.toUInt8

def fromAF? x :=
  let x := toUpper x
  inRange (asciiA...=asciiF) x |>.thenSome (10 + x - asciiA)

@[inline]
public def nibbleOfHexDigit? (hexDigit : UInt8) : Option UInt8 :=
  from09? hexDigit <|> fromAF? hexDigit

@[inline]
public def hexDigitOfNibble (nibble : UInt8) : UInt8 :=
  let nibble := nibble &&& 0x0f
  if nibble < 10 then ascii0 + nibble else 'a'.toUInt8 + nibble - 10

end Numeral
