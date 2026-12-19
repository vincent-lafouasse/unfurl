module

public import Unfurl.Core.Cursor

import Std.Data.Iterators.Producers.Range

namespace Escape

public inductive Error where
  | invalid (lexeme : ByteSlice)
  | unterminated (lexeme : ByteSlice)

def letterByteTableData : Array (UInt8 × UInt8) :=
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

def sortByFst (table : Array (UInt8 × UInt8)) :=
  table.qsort λ (x, _) (y, _) => x < y

def letterByteTable : Array (UInt8 × UInt8) :=
  sortByFst letterByteTableData

def swap (table : Array (UInt8 × UInt8)) :=
  let (fst, snd) := table.unzip
  Array.zip snd fst

def byteLetterTable : Array (UInt8 × UInt8) :=
  sortByFst (swap letterByteTableData)

def isSorted (table : Array UInt8) :=
  let growing i := (table[i]! < table[i + 1]! : Bool)
  (0...(table.size - 1)).iter.map growing |>.all id

#guard isSorted byteLetterTable.unzip.fst

#guard isSorted letterByteTable.unzip.fst

def tablesAgree : Bool :=
  letterByteTable == sortByFst (swap byteLetterTable)

#guard tablesAgree

def find? (key : UInt8) (table : Array (UInt8 × UInt8)) : Option UInt8 :=
  let get (i : Nat) (h : i < table.size) : UInt8 := table[i].fst
  let rec iter (lo hi : Nat) (h : hi ≤ table.size) : Option UInt8 :=
    if hlt : lo < hi then
      let mid := lo + (hi - lo) / 2
      have hm : mid < table.size := by omega
      match compare (get mid hm) key with
      | .lt => iter (mid + 1) hi h
      | .gt => iter lo mid (by omega)
      | .eq => some table[mid].snd
    else none
  iter 0 table.size (Nat.le_refl _)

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
