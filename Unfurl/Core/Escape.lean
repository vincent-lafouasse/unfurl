module

public import Unfurl.Core.Cursor

import Std.Data.Iterators.Producers.Range

namespace Escape

public inductive Error where
  | invalid (lexeme : ByteSlice)
  | unterminated (lexeme : ByteSlice)

def letterByteTable : Array (UInt8 × UInt8) :=
  #[
    ('"'.toUInt8, '"'.toUInt8),
    ('\''.toUInt8, '\''.toUInt8),
    ('\\'.toUInt8, '\\'.toUInt8),
    ('a'.toUInt8, 0x07),
    ('b'.toUInt8, 0x08),
    ('e'.toUInt8, 0x1b),
    ('f'.toUInt8, 0x0c),
    ('n'.toUInt8, '\n'.toUInt8),
    ('r'.toUInt8, '\r'.toUInt8),
    ('t'.toUInt8, '\t'.toUInt8),
    ('v'.toUInt8, 0x0b),
  ]

def byteLetterTable : Array (UInt8 × UInt8) :=
  #[
    (0x07, 'a'.toUInt8),
    (0x08, 'b'.toUInt8),
    ('\t'.toUInt8, 't'.toUInt8),
    ('\n'.toUInt8, 'n'.toUInt8),
    (0x0b, 'v'.toUInt8),
    (0x0c, 'f'.toUInt8),
    ('\r'.toUInt8, 'r'.toUInt8),
    (0x1b, 'e'.toUInt8),
    ('"'.toUInt8, '"'.toUInt8),
    ('\''.toUInt8, '\''.toUInt8),
    ('\\'.toUInt8, '\\'.toUInt8),
  ]

def isSorted (table : Array UInt8) :=
    let growing i := (table[i]! ≤ table[i + 1]! : Bool)
    (0...(table.size - 1)).iter.map growing |>.all id

#guard isSorted byteLetterTable.unzip.fst

#guard isSorted letterByteTable.unzip.fst

def bytePairFstLE : (UInt8 × UInt8) → (UInt8 × UInt8) → Bool := λ (x1, _) (x2, _) => x1 < x2

def irrelevant : UInt8 :=
  0

def find? (key : UInt8) (table : Array (UInt8 × UInt8)) :=
  table.binSearch (key, irrelevant) bytePairFstLE |>.map (·.snd)

#guard find? 'a'.toUInt8 letterByteTable == some 0x07

#guard find? 'f'.toUInt8 letterByteTable == some 0x0c

#guard find? 67 letterByteTable == none

-- @[inline]
public def byteOfLetter? (letter : UInt8) : Option UInt8 :=
  find? letter letterByteTable

-- @[inline]
public def letterOfByte? (byte : UInt8) : Option UInt8 :=
  find? byte byteLetterTable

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
