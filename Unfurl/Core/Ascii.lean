module

import Base.Combinator

public instance : Coe UInt8 Char where
  coe := Char.ofUInt8

@[inline]
public def UInt8.isWhitespace :=
  Char.isWhitespace ∘ Char.ofUInt8

@[inline]
public def UInt8.isDigit :=
  Char.isDigit ∘ Char.ofUInt8

@[inline]
public def UInt8.isLower :=
  Char.isLower ∘ Char.ofUInt8

@[inline]
public def UInt8.isUpper :=
  Char.isUpper ∘ Char.ofUInt8

@[inline]
public def UInt8.isAlpha :=
  Combinator.either isUpper isLower

@[inline]
public def UInt8.isAlphanum :=
  Combinator.either isAlpha isDigit

@[inline]
public def byteInString (s : String.Slice) (b : UInt8) : Bool :=
  s.bytes.any (· == b)
