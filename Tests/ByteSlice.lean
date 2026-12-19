module

import Unfurl.Core.ByteSlice

public import Tests.Infra.TestSuite

namespace ByteSliceTest

open ByteSlice

def testSlice : ByteSlice :=
  ByteArray.mk #[0, 1, 2] |>.toByteSlice

def emptySlice : ByteSlice :=
  ByteArray.empty.toByteSlice

def printableSlice : ByteSlice :=
  ByteArray.mk #['a'.toUInt8, 'b'.toUInt8, 'c'.toUInt8] |>.toByteSlice

def asString (s : ByteSlice) : String :=
  ToString.toString s

def tests : Array Bool :=
  #[
    emptySlice.isEmpty,
    not testSlice.isEmpty,
    emptySlice.get? 0 == .none,
    testSlice.get? 0 == .some 0,
    testSlice.get? 1 == .some 1,
    testSlice.get? 2 == .some 2,
    testSlice.get? 3 == .none,
    foldl (· * ·) 0 emptySlice == 0,
    foldl (· * ·) 0 testSlice == 0,
    foldl (· + ·) 0 emptySlice == 0,
    foldl (· + ·) 0 testSlice == 3,
  ]

def testByteSliceFailures : Array Nat :=
  let failures := Array.filter (λ (passed, _) => not passed) (Array.zipIdx tests)
  let (_, indices) := Array.unzip failures
  indices

end ByteSliceTest
