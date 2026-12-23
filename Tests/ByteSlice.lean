module

import Unfurl.Core.ByteSlice

public import Tests.Infra.TestSuite

namespace ByteSliceTest

def slice (s : String) : ByteSlice :=
  s.toUTF8

def empty : ByteSlice :=
  slice ""

def abc : ByteSlice :=
  slice "abc"

def digits : ByteSlice :=
  ByteArray.mk #[0, 1, 2]

-- "xabcy" sliced to "abc": the slice neither starts nor ends with its array
def inner : ByteSlice :=
  "xabcy".toUTF8.toByteSlice 1 4

def isA (b : UInt8) : Bool :=
  b == 'a'.toUInt8

def isLetter (b : UInt8) : Bool :=
  'a'.toUInt8 ≤ b && b ≤ 'c'.toUInt8

def pushDigit (acc : Nat) (b : UInt8) : Nat :=
  10 * acc + b.toNat

def tests : Array (String × Bool) :=
  #[
    ("isEmpty on empty", empty.isEmpty),
    ("not isEmpty", not abc.isEmpty),
    ("index on empty", empty[0]? == none),
    ("index first", digits[0]? == some 0),
    ("index last", digits[2]? == some 2),
    ("index past end", digits[3]? == none),
    ("index past end of inner slice", inner[3]? == none),
    ("front? on empty", empty.front? == none),
    ("front?", abc.front? == some 'a'.toUInt8),
    ("front? of inner slice", inner.front? == some 'a'.toUInt8),
    ("take on empty", empty.take 2 == empty),
    ("take 0", abc.take 0 == empty),
    ("take 2", abc.take 2 == slice "ab"),
    ("take past end", abc.take 5 == abc),
    ("take past end of inner slice", inner.take 5 == abc),
    ("drop on empty", empty.drop 2 == empty),
    ("drop 0", abc.drop 0 == abc),
    ("drop 2", abc.drop 2 == slice "c"),
    ("drop past end", abc.drop 5 == empty),
    ("drop 2 of inner slice", inner.drop 2 == slice "c"),
    ("popFront on empty", empty.popFront == empty),
    ("popFront", abc.popFront == slice "bc"),
    ("foldl on empty", empty.foldl pushDigit 7 == 7),
    ("foldl goes left to right", digits.foldl pushDigit 0 == 12),
    ("any on empty", not (empty.any isA)),
    ("any matches last", (slice "cba").any isA),
    ("any without match", not ((slice "bcd").any isA)),
    ("any ignores bytes outside inner slice", not (inner.any (· == 'y'.toUInt8))),
    ("all on empty", empty.all isA),
    ("all", abc.all isLetter),
    ("all fails on last", not ((slice "abx").all isLetter)),
    ("all ignores bytes outside inner slice", inner.all isLetter),
    ("startsWith empty string", abc.startsWith ""),
    ("startsWith prefix", abc.startsWith "ab"),
    ("startsWith itself", abc.startsWith "abc"),
    ("not startsWith longer string", not (abc.startsWith "abcd")),
    ("not startsWith other string", not (abc.startsWith "b")),
    ("startsWith on empty", not (empty.startsWith "a")),
    ("not startsWith past end of inner slice", not (inner.startsWith "abcy")),
    ("isString on empty", empty.isString ""),
    ("isString", abc.isString "abc"),
    ("not isString prefix", not (abc.isString "ab")),
    ("not isString longer", not (abc.isString "abcd")),
    ("isString of inner slice", inner.isString "abc"),
    ("toString of empty", toString empty == ""),
    ("toString", toString abc == "abc"),
    ("toString of inner slice", toString inner == "abc"),
    ("toString decodes UTF-8", toString (slice "aé→😀") == "aé→😀"),
  ]

def testByteSliceFailures : Array String :=
  tests.filter (!·.snd) |>.map Prod.fst

end ByteSliceTest
