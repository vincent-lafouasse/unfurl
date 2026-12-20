module

import all Tests.Infra.TestSuite
import all Tests.Lexer
import all Tests.ByteSlice
import all Tests.Escape

open TestSuite in
def lexerRunSuite : IO UInt32 := do
  let suite := LexerTest.suite
  let outcomes := checkSuite suite
  let summary ← present outcomes
  let () ← IO.println s!"Lexer tests: {summary.passed}/{summary.total}"
  let exit := if summary.ok then 0 else 1
  pure exit

open TestSuite in
def tokenizeRunSuite : IO UInt32 := do
  let suite := LexerTest.Tokenize.suite
  let outcomes := checkSuite suite
  let summary ← present outcomes
  let () ← IO.println s!"Tokenize tests: {summary.passed}/{summary.total}"
  let exit := if summary.ok then 0 else 1
  pure exit

open TestSuite in
def lexerBytesRunSuite : IO UInt32 := do
  let suite := LexerTest.Bytes.suite
  let outcomes := checkSuite suite
  let summary ← present outcomes
  let () ← IO.println s!"Lexer byte tests: {summary.passed}/{summary.total}"
  let exit := if summary.ok then 0 else 1
  pure exit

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
  let lexer ← lexerRunSuite
  if lexer != 0 then return lexer
  let tokenize ← tokenizeRunSuite
  if tokenize != 0 then return tokenize
  lexerBytesRunSuite
