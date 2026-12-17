module

import all Unfurl.SExpr

import Tests.Infra

namespace LexerTest

open SExpr

structure Spec where
  name : String
  input : String
  expected : Except LexError Token

structure Result extends Spec where
  status : TestInfra.TestStatus
  actual : Except LexError Token

def runTest (spec : Spec) : Result :=
  let actual := nextToken spec.input |> Except.map Prod.fst
  let status := if spec.expected == actual then .pass else .fail
  { toSpec := spec, status, actual }

def testReport (res : Result) : String :=
  s!"{res.name}\n" ++ s!"for input\n\t{res.input}\n" ++ s!"expected\n\t{res.expected}\n" ++
    s!"was\n\t{res.actual}\n"

public def runSuite : IO Bool := do
  let specs : List Spec := [⟨"LParen 1", "(", pure .lParen⟩]
  let results := List.map runTest specs
  let reports : List String :=
    List.foldl
        (λ (acc : List String) (res : Result) =>
          if res.status == .fail then List.cons (testReport res) acc else acc)
        [] (List.reverse results) |>
      List.reverse
  let nTest := List.length specs
  let nFail := List.length reports
  let nOk := nTest - nFail
  let status : TestInfra.TestStatus := if nFail == 0 then .pass else .fail
  let () ← List.foldlM (λ () report => IO.println report) () reports
  let () ← IO.println s!"{status}: {nOk}/{nTest}"
  return nFail == 0

end LexerTest
