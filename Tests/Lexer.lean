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
  status : TestStatus
  actual : Except LexError Token

instance : BEq (Except LexError Token) where
  beq ex1 ex2 :=
    match ex1, ex2 with
    | .ok tok1, .ok tok2 => tok1 == tok2
    | .error err1, .error err2 => err1 == err2
    | _, _ => false

def runTest (spec : Spec) : Result :=
  let actual := nextToken spec.input |> Except.map Prod.fst
  let status := if spec.expected == actual then .pass else .fail
  { toSpec := spec, status, actual }

instance : ToString (Except LexError Token) where
  toString ex :=
    match ex with
    | .ok tok => s!"Ok {tok}"
    | .error err => s!"Err {err}"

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
  let status := if nFail == 0 then TestStatus.pass else TestStatus.fail
  let () ← List.foldlM (λ () report => IO.println report) () reports
  let () ← IO.println s!"{status}: {nOk}/{nTest}"
  return nFail == 0

end LexerTest
