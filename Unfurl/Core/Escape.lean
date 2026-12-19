module

public import Unfurl.Core.Cursor

namespace Escape

public inductive Error where
  | invalid (lexeme : ByteSlice)
  | unterminated (lexeme : ByteSlice)

-- @[inline]
public def byteOfLetter? (letter : UInt8) : Option UInt8 :=
  sorry

-- @[inline]
public def letterOfByte? (byte : UInt8) : Option UInt8 :=
  sorry

-- @[inline]
public def nibbleOfHexDigit? (hexDigit : UInt8) : Option UInt8 :=
  sorry

-- @[inline]
public def hexDigitOfNibble (nibble : UInt8) : UInt8 :=
  sorry

public def parse (atBackslash : Cursor) : Except Error (UInt8 × Cursor) :=
  sorry

-- @[inline]
public def pushRendered (acc : String) (byte : UInt8) : String :=
  sorry

end Escape
