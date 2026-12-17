import Test.Lexer

def main : IO UInt32 := do
  let ok ← run_lexer_tests
  return if ok then 0 else 1
