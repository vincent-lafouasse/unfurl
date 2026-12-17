module

universe u v

namespace TestInfra

-- deprecated, won't exist soon
public inductive TestStatus where
  | pass
  | fail
  deriving BEq

-- deprecated, won't exist soon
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

end TestInfra

namespace TestSuite

public structure Case (α : Type u) (β : Type v) where
  name : String
  input : α
  expected : β

public structure Outcome where
  name : String
  pass : Bool
  report : String

public structure Checker (α : Type u) (β : Type v) where
  run : α → β
  report : (case : Case α β) → (actual : β) → String

def check [BEq β] (checker : Checker α β) (case : Case α β) : Outcome :=
    let actual := checker.run case.input
    let name := case.name
    let pass := case.expected == actual
    let report := checker.report case actual
    { name, pass, report }

public structure TestSuite (α : Type u) (β : Type v) where
  checker : Checker α β
  cases : List (Case α β)

def checkSuite [BEq β] (checker : Checker α β) (suite : List (Case α β)) : List Outcome :=
  List.map (check checker) suite

public structure Summary where
  passed : Nat := 0
  total : Nat := 0

public def Summary.ok (s : Summary) : Bool :=
  s.passed == s.total

public def present (outcomes : List Outcome) : IO Summary :=
  let f (acc : Summary) (oc : Outcome) : IO Summary := do
    let passed := acc.passed + if oc.pass then 1 else 0
    let total := acc.total + 1
    let () ←
      if !oc.pass then
        IO.println oc.report
    pure { passed, total }
  List.foldlM f (init := {}) outcomes

end TestSuite
