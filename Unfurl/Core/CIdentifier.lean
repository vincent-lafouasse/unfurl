module

public import Unfurl.Core.ByteSlice
public import Unfurl.Core.Ascii

import Base.Combinator

namespace CIdentifier

@[inline]
public def isStartByte : UInt8 → Bool :=
  Combinator.either UInt8.isAlpha (· == '_')

@[inline]
public def isBodyByte : UInt8 → Bool :=
  Combinator.either isStartByte UInt8.isDigit

public def isValid (s : ByteSlice) : Bool :=
  let startOk := s.front?.any isStartByte
  let restOk := s.foldl (λ acc b => acc && isBodyByte b) true
  startOk && restOk

end CIdentifier
