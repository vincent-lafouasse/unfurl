module

public import Unfurl.Core.ByteSlice
public import Unfurl.Core.Ascii

import Unfurl.Core.Combinator

namespace CIdentifier

public def charInIdentStartSet :=
  Combinator.either UInt8.isAlpha (λ c => c == '_')

public def charInIdentSet :=
  Combinator.either charInIdentStartSet UInt8.isDigit

public def isValidIdentifier (s : ByteSlice) : Bool :=
  let startOk := s.front?.filter charInIdentStartSet |>.isSome
  let restOk := s.foldl (λ acc b => acc && charInIdentSet b) true
  startOk && restOk

end CIdentifier
