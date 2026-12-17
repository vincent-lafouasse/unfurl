module

universe u

public inductive TestStatus where
  | pass
  | fail
  deriving BEq

public instance : ToString TestStatus where
  toString status :=
    match status with
    | .pass => "Pass"
    | .fail => "Fail"

public instance [BEq ε] [BEq α] : BEq (Except ε α) where
  beq ex1 ex2 :=
    match ex1, ex2 with
    | .ok a1, .ok a2 => a1 == a2
    | .error err1, .error err2 => err1 == err2
    | _, _ => false

public structure Case (α β : Type u) [BEq β] [ToString β] [ToString α] where
  name : String
  input : α
  expected : β

public structure Outcome where
  name : String
  pass : Bool
  report : String

section check

public structure Checker (α β : Type u) [BEq β] [ToString β] [ToString α] where
  run : α → β
  report : Case α β → β → String

public def check {α β : Type u} [BEq β] [ToString β] [ToString α] (checker : Checker α β)
    (case : Case α β) : Outcome :=
    let actual := checker.run case.input
    let name := case.name
    let pass := case.expected == actual
    let report := checker.report case actual
    { name, pass, report }

public def runSuite (α β : Type u) [BEq β] [ToString β] [ToString α] (suite : List (Case α β))
    (checker : Checker α β) : List Outcome :=
  List.map (check checker) suite

public structure Summary where
  passed : Int := 0
  total : Int := 0

public def present (outcomes : List Outcome) : IO Summary :=
  let f (acc : Summary) (oc : Outcome) : IO Summary := do
    let pass := if oc.pass then 1 else 0
    let passed := acc.passed + pass
    let total := acc.total + 1
    let () ← if oc.pass then IO.println oc.report
    pure { passed, total }
  List.foldlM f ({} : Summary) outcomes

end check
