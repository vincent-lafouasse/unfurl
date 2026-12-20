module

import Std.Data.Iterators.Producers.Range

import Base.Bool
import Base.Option
public import Unfurl.Core.Cursor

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

def bsearch? (key : UInt8) (table : Array (UInt8 × UInt8)) : Option UInt8 :=
  let rec iter (lo hi : Nat) (h : hi ≤ table.size) : Option UInt8 :=
    if hlt : lo < hi then
      let mid := lo + (hi - lo) / 2
      have hm : mid < table.size := by omega
      match compare table[mid].fst key with
      | .lt => iter (mid + 1) hi h
      | .gt => iter lo mid (by omega)
      | .eq => some table[mid].snd
    else none
  iter 0 table.size (Nat.le_refl _)

#guard bsearch? 'a'.toUInt8 letterByteTable == some 0x07

#guard bsearch? 'f'.toUInt8 letterByteTable == some 0x0c

#guard bsearch? 67 letterByteTable == none

@[inline]
public def byteOfLetter? (letter : UInt8) : Option UInt8 :=
  bsearch? letter letterByteTable

@[inline]
public def letterOfByte? (byte : UInt8) : Option UInt8 :=
  bsearch? byte byteLetterTable

def inRange (range : Std.Rcc UInt8) : UInt8 → Bool :=
  Combinator.both (range.lower ≤ ·) (· ≤ range.upper)

def ascii0 :=
  '0'.toUInt8

def ascii9 :=
  '9'.toUInt8

def asciiA :=
  'A'.toUInt8

def asciiF :=
  'F'.toUInt8

def from09? x :=
  inRange (ascii0...=ascii9) x |>.thenSome (x - ascii0)

def toUpper (x : UInt8) :=
  x |> Char.ofUInt8 |> Char.toUpper |>.toUInt8

def fromAF? x :=
  let x := toUpper x;
  inRange (asciiA...=asciiF) x |>.thenSome (10 + x - asciiA)

@[inline]
public def nibbleOfHexDigit? (hexDigit : UInt8) : Option UInt8 :=
  from09? hexDigit <|> fromAF? hexDigit

@[inline]
public def hexDigitOfNibble (nibble : UInt8) : UInt8 :=
  let nibble := nibble &&& 0x0f
  if nibble < 10 then ascii0 + nibble else 'a'.toUInt8 + nibble - 10

def terminates := Combinator.either (· == '\n') (· == '"')

public def parse (atBackslash : Cursor) : Except Error (UInt8 × Cursor) := do
  let l := atBackslash.advance
  let tag ← l.front?.okOrElse λ () => Error.unterminated (atBackslash.take 1).fst
  if (tag == '\n') then throw <| Error.unterminated (atBackslash.take 1).fst
  if let some byte := byteOfLetter? tag then return (byte, l.advance)
  if tag != 'x' then throw <| Error.invalid (atBackslash.take 2).fst
  let l := l.advance
  let hex1 ← l.front?.okOrElse λ () => Error.unterminated (atBackslash.take 3).fst
  if terminates hex1 then throw <| Error.unterminated (atBackslash.take 2).fst
  match nibbleOfHexDigit? hex1 with
  | none => throw <| Error.invalid (atBackslash.take 3).fst
  | some msn =>
    let l := l.advance
    let hex2 ← l.front?.okOrElse λ () => Error.unterminated (atBackslash.take 4).fst
    if terminates hex2 then throw <| Error.unterminated (atBackslash.take 3).fst
    match nibbleOfHexDigit? hex2 with
    | none => throw <| Error.invalid (atBackslash.take 4).fst
    | some lsn =>
      let byte := msn * 16 + lsn
      pure <| (byte, l.advance)

-- @[inline]
public def render (byte : UInt8) : String :=
  if let some letter := letterOfByte? byte then
    let letter := Char.ofUInt8 letter
    s!"\\{letter}"
  else
    let digits := [byte / 16, byte % 16] |>.map hexDigitOfNibble |>.map Char.ofUInt8
    s!"\\x{digits[0]!}{digits[1]!}"

end Escape
