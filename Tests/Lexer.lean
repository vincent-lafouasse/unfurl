module

import all Unfurl.SExpr

namespace SExpr

structure LexerTestSpec where
  name : String
  input : String
  expected : Except LexError Token

inductive PassFail where
  | pass
  | fail

structure LexerTestResult extends LexerTestSpec where
  status : PassFail
  actual : Except LexError Token

deriving instance BEq for PassFail

instance : ToString PassFail where
  toString status :=
    match status with
    | .pass => "Pass"
    | .fail => "Fail"

def testExpectEq (e1 e2 : Except LexError Token) : Bool :=
  match e1, e2 with
  | .ok tok1, .ok tok2 => tok1 == tok2
  | .error err1, .error err2 => err1 == err2
  | _, _ => false

def runTest (spec : LexerTestSpec) : LexerTestResult :=
  let actual := nextToken spec.input |> Except.map Prod.fst
  let status := if testExpectEq spec.expected actual then .pass else .fail
  { toLexerTestSpec := spec, status, actual }

instance : ToString (Except LexError Token) where
  toString ex :=
    match ex with
    | .ok tok => s!"Ok {tok}"
    | .error err => s!"Err {err}"

def testReport (res : LexerTestResult) : String :=
  s!"{res.name}\n" ++ s!"for input\n\t{res.input}\n" ++ s!"expected\n\t{res.expected}\n" ++
    s!"was\n\t{res.actual}\n"

public def runLexerTests : IO Bool := do
  let specs : List LexerTestSpec := [⟨"LParen 1", "(", pure .lParen⟩]
  let results := List.map runTest specs
  let reports : List String :=
    List.foldl
        (λ (acc : List String) (res : LexerTestResult) =>
          if res.status == .fail then List.cons (testReport res) acc else acc)
        [] (List.reverse results) |>
      List.reverse
  let nTest := List.length specs
  let nFail := List.length reports
  let nOk := nTest - nFail
  let status := if nFail == 0 then PassFail.pass else PassFail.fail
  let () ← List.foldlM (λ () report => IO.println report) () reports
  let () ← IO.println s!"{status}: {nOk}/{nTest}"
  return nFail == 0

end SExpr
