module

import Unfurl.Core.ByteSlice

public import Tests.Infra.TestSuite

namespace ByteSliceTest

open ByteSlice

def testSlice : ByteSlice :=
  ByteArray.mk #[0, 1, 2]

def emptySlice : ByteSlice :=
  ByteArray.empty

def printableSlice : ByteSlice :=
  Option.get! (ByteArray.ofString "abc")

def asString (s : ByteSlice) : String :=
  ToString.toString s

def tests : Array Bool :=
  #[
    emptySlice.isEmpty,
    not testSlice.isEmpty,
    emptySlice[0]? == .none,
    testSlice[0]? == .some 0,
    testSlice[1]? == .some 1,
    testSlice[2]? == .some 2,
    testSlice[3]? == .none,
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
