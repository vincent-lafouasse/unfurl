module

import all Tests.Infra.TestSuite
import all Tests.Lexer
import all Tests.ByteSlice
import all Tests.Escape

open TestSuite in
def runSuite [BEq β] (label : String) (suite : TestSuite α β) : IO UInt32 := do
  let summary ← present (checkSuite suite)
  let () ← IO.println s!"{label}: {summary.passed}/{summary.total}"
  pure <| if summary.ok then 0 else 1

def byteSliceRun : IO UInt32 := do
  let failures := ByteSliceTest.testByteSliceFailures
  if failures.isEmpty then pure 0
  else
    let () ← IO.println s!"ByteSlice failures: {failures}"
    pure 1

def lexerBasicRun : IO UInt32 := do
  let failures := LexerTest.Basic.testLexerBasicFailures
  if failures.isEmpty then pure 0
  else
    let () ← IO.println s!"Lexer basic failures: {failures}"
    pure 1

open TestSuite in
def escapeRunSuite : IO UInt32 := do
  let failures := EscapeTest.lookupFailures
  let () ← failures.forM IO.println
  let () ← IO.println s!"Escape lookups: {EscapeTest.lookupTests.length - failures.length}/{EscapeTest.lookupTests.length}"
  let outcomes := checkSuite EscapeTest.suite
  let summary ← present outcomes
  let () ← IO.println s!"Escape parse tests: {summary.passed}/{summary.total}"
  let renderFailures := EscapeTest.renderFailures ()
  let () ← renderFailures.forM IO.println
  let renderTotal := EscapeTest.renderTests () |>.length
  let () ← IO.println s!"Escape render tests: {renderTotal - renderFailures.length}/{renderTotal}"
  let exit := if summary.ok && failures.isEmpty && renderFailures.isEmpty then 0 else 1
  pure exit

public def main : IO UInt32 := do
  let byteSlice ← byteSliceRun
  if byteSlice != 0 then return byteSlice
  let lexerBasic ← lexerBasicRun
  if lexerBasic != 0 then return lexerBasic
  let escape ← escapeRunSuite
  if escape != 0 then return escape
  let lexer ← runSuite "Lexer tests" LexerTest.suite
  if lexer != 0 then return lexer
  let tokenize ← runSuite "Tokenize tests" LexerTest.Tokenize.suite
  if tokenize != 0 then return tokenize
  runSuite "Lexer byte tests" LexerTest.Bytes.suite
