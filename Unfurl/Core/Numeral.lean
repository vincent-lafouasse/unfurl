module

public import Unfurl.Core.ByteSlice
public import Unfurl.Core.Ascii

import Base.Combinator
import Base.Option
import Std.Data.Iterators.Producers.Range
import Unfurl.Core.Escape

namespace Numeral

def separatesDigits (firstDigit : Nat) (s : ByteSlice) (i : Nat) : Bool :=
  let isQuote (i : Nat) := s[i]? == some '\''.toUInt8
  isQuote i && firstDigit < i && !isQuote (i - 1) && i + 1 < s.size

public def isValidNat (s : ByteSlice) : Bool :=
  let badLeadingZero := s.size > 1 && s.startsWith "0"
  let allDigits := (0...s.size).iter.all λ i => s[i]?.any UInt8.isDigit || separatesDigits 0 s i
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
  ByteSlice.foldl (λ acc byte => if byte == '\'' then acc else 10 * acc + fromAscii byte) 0 s

@[inline]
public def parseInt (s : ByteSlice) : Int :=
  let (sign, s) := if s.startsWith "-" then (-1, s.popFront) else (1, s)
  sign * parseNat s

@[inline]
public def isIntStartByte :=
  Combinator.either UInt8.isDigit (· == '-')

def isHex (s : ByteSlice) : Bool :=
  s.startsWith "0x" || s.startsWith "0X"

def isBinary (s : ByteSlice) : Bool :=
  s.startsWith "0b" || s.startsWith "0B"

public def isUnsigned : ByteSlice → Bool :=
  Combinator.either isHex isBinary

def digitOfByte? (radix : Nat) (byte : UInt8) : Option Nat :=
  Escape.nibbleOfHexDigit? byte |>.map UInt8.toNat |>.filter (· < radix)

public def parseUnsigned (s : ByteSlice) : Except ByteSlice Nat :=
  let radix := if isHex s then 16 else 2
  let pushDigit (acc i : Nat) : Except ByteSlice Nat :=
    if separatesDigits 2 s i then .ok acc
    else
      s[i]?.bind (digitOfByte? radix)
        |>.map (radix * acc + ·)
        |>.okOr s[*...=i]
  if s.size <= 2 then .error s else (2...s.size).iter.foldM pushDigit 0

end Numeral
