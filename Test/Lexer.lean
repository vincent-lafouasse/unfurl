import Unfurl.SExpr

structure SExpr.LexerTestSpec where
  name : String
  input : String
  expected : Except LexError Token

inductive PassFail where
  | pass
  | fail

structure SExpr.LexerTestResult extends LexerTestSpec where
  status : PassFail
  actual : Except LexError Token

deriving instance BEq for PassFail

instance : ToString PassFail where
  toString status :=
    match status with
    | .pass => "Pass"
    | .fail => "Fail"

def SExpr.test_expect_eq (e1 e2 : Except LexError Token) : Bool :=
  match e1, e2 with
  | .ok tok1, .ok tok2 => tok1 == tok2
  | .error err1, .error err2 => err1 == err2
  | _, _ => false

def SExpr.run_test (spec : LexerTestSpec) : LexerTestResult :=
  let actual := next_token spec.input
    |> Except.map Prod.fst
  let status := if test_expect_eq spec.expected actual then .pass else .fail
  { toLexerTestSpec := spec, status, actual }

open SExpr in
instance : ToString (Except LexError Token) where
  toString ex :=
    match ex with
    | .ok tok => s!"Ok {tok}"
    | .error err => s!"Err {err}"

open SExpr in
def test_report (res : LexerTestResult) : String :=
  s!"{res.name}\n" ++
  s!"for input\n\t{res.input}\n" ++
  s!"expected\n\t{res.expected}\n" ++
  s!"was\n\t{res.actual}\n"

def run_lexer_tests : IO Bool := do
  let specs : List SExpr.LexerTestSpec := [
    ⟨"LParen 1", "(", pure .LParen⟩
  ]
  let results := List.map SExpr.run_test specs
  let reports : List String := List.foldl
    (λ (acc : List String) (res : SExpr.LexerTestResult) =>
      if res.status == .fail
      then List.cons (test_report res) acc else acc)
    [] (List.reverse results) |> List.reverse
  let n_test := List.length specs
  let n_fail := List.length reports
  let n_ok := n_test - n_fail
  let status := if n_fail == 0 then PassFail.pass else PassFail.fail
  let () ← List.foldlM (λ () report => IO.println report) () reports
  let () ← IO.println s!"{status}: {n_ok}/{n_test}"
  return n_fail == 0
