module

public import Unfurl.Core.ByteSlice
public import Unfurl.Core.Ascii

import Unfurl.Core.Combinator

namespace CIdentifier

public def isStartByte :=
  Combinator.either UInt8.isAlpha (λ c => c == '_')

public def isBodyByte :=
  Combinator.either isStartByte UInt8.isDigit

public def isValid (s : ByteSlice) : Bool :=
  let startOk := s.front?.filter isStartByte |>.isSome
  let restOk := s.foldl (λ acc b => acc && isBodyByte b) true
  startOk && restOk

end CIdentifier
