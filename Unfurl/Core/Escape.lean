module

public import Unfurl.Core.Cursor

namespace Escape

public inductive Error where
  | invalid (lexeme : ByteSlice)
  | unterminated (lexeme : ByteSlice)

def letterByteTable : Array (UInt8 × UInt8) :=
  #[
    ('n'.toUInt8, '\n'.toUInt8),
    ('t'.toUInt8, '\t'.toUInt8),
    ('r'.toUInt8, '\r'.toUInt8),
    ('\\'.toUInt8, '\\'.toUInt8),
    ('"'.toUInt8, '"'.toUInt8),
    ('\''.toUInt8, '\''.toUInt8),
    ('b'.toUInt8, 0x08),
    ('a'.toUInt8, 0x07),
    ('v'.toUInt8, 0x0b),
    ('f'.toUInt8, 0x0c),
    ('e'.toUInt8, 0x1b),
  ]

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
