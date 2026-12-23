module

import Base.Combinator

public instance : Coe UInt8 Char where
  coe := Char.ofUInt8

@[inline]
public def UInt8.isWhitespace : UInt8 → Bool :=
  Char.isWhitespace ∘ Char.ofUInt8

@[inline]
public def UInt8.isDigit : UInt8 → Bool :=
  Char.isDigit ∘ Char.ofUInt8

@[inline]
public def UInt8.isLower : UInt8 → Bool :=
  Char.isLower ∘ Char.ofUInt8

@[inline]
public def UInt8.isUpper : UInt8 → Bool :=
  Char.isUpper ∘ Char.ofUInt8

@[inline]
public def UInt8.toUpper : UInt8 → UInt8 :=
  Char.toUInt8 ∘ Char.toUpper ∘ Char.ofUInt8

@[inline]
public def UInt8.isAlpha : UInt8 → Bool :=
  Combinator.either isUpper isLower

@[inline]
public def UInt8.isAlphanum : UInt8 → Bool :=
  Combinator.either isAlpha isDigit

@[inline]
public def byteInString (s : String.Slice) (b : UInt8) : Bool :=
  s.bytes.any (· == b)
