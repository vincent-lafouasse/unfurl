module

import Std.Data.Iterators.Producers.Range

import Base.Bool
import Base.Option
public import Unfurl.Core.Numeral

namespace Escape

public inductive Error where
  | invalid (lexeme : ByteSlice)
  | unterminated (lexeme : ByteSlice)

def tagByteTableData : Array (UInt8 × UInt8) :=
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

def sortByFst (table : Array (UInt8 × UInt8)) : Array (UInt8 × UInt8) :=
  table.qsort λ (x, _) (y, _) => x < y

def tagByteTable : Array (UInt8 × UInt8) :=
  sortByFst tagByteTableData

def swap (table : Array (UInt8 × UInt8)) : Array (UInt8 × UInt8) :=
  let (fst, snd) := table.unzip
  Array.zip snd fst

def byteTagTable : Array (UInt8 × UInt8) :=
  sortByFst (swap tagByteTableData)

def isSorted (table : Array UInt8) : Bool :=
  let growing i := (table[i]! < table[i + 1]! : Bool)
  (0...(table.size - 1)).iter.map growing |>.all id

#guard isSorted byteTagTable.unzip.fst

#guard isSorted tagByteTable.unzip.fst

def tablesAgree : Bool :=
  tagByteTable == sortByFst (swap byteTagTable)

#guard tablesAgree

def bsearch? (key : UInt8) (table : Array (UInt8 × UInt8)) : Option UInt8 :=
  go 0 table.size (Nat.le_refl _)
where
  go (lo hi : Nat) (h : hi ≤ table.size) : Option UInt8 :=
    if hlt : lo < hi then
      let mid := lo + (hi - lo) / 2
      have hm : mid < table.size := by omega
      match compare table[mid].fst key with
      | .lt => go (mid + 1) hi h
      | .gt => go lo mid (by omega)
      | .eq => some table[mid].snd
    else none

#guard bsearch? 'a'.toUInt8 tagByteTable == some 0x07

#guard bsearch? 'f'.toUInt8 tagByteTable == some 0x0c

#guard bsearch? 67 tagByteTable == none

@[inline]
public def byteOfTag? (tag : UInt8) : Option UInt8 :=
  bsearch? tag tagByteTable

@[inline]
public def tagOfByte? (byte : UInt8) : Option UInt8 :=
  bsearch? byte byteTagTable

public def parse (s : ByteSlice) (_onBackslash : s.front? = some '\\'.toUInt8) : Except Error (UInt8 × ByteSlice) := do
  let some tag := s[1]? | throw (.unterminated s)
  if let some byte := byteOfTag? tag then return (byte, s.drop 2)
  if tag != 'x' then throw (.invalid <| s.take 2)
  let some msDigit := s[2]? | throw (.unterminated s)
  let some msn := Numeral.nibbleOfHexDigit? msDigit | throw (.invalid <| s.take 3)
  let some lsDigit := s[3]? | throw (.unterminated s)
  let some lsn := Numeral.nibbleOfHexDigit? lsDigit | throw (.invalid <| s.take 4)
  pure (msn * 16 + lsn, s.drop 4)

@[inline]
public def render (byte : UInt8) : String :=
  if let some tag := tagOfByte? byte then
    let tag := Char.ofUInt8 tag
    s!"\\{tag}"
  else
    let digit nibble := Char.ofUInt8 (Numeral.hexDigitOfNibble nibble)
    s!"\\x{digit (byte / 16)}{digit (byte % 16)}"

end Escape
