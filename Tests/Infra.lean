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
  check : Case α β → Outcome

def Checker.make (α β : Type u) [BEq β] [ToString β] [ToString α] (run : α → β)
    (report : Case α β → β → String) : Checker α β
    where
  run := run
  report := report
  check c :=
    let actual := run c.input
    let name := c.name
    let pass := c.expected == actual
    let report := report c actual
    { name, pass, report }

def runSuite (α β : Type u) [BEq β] [ToString β] [ToString α] (suite : List (Case α β))
    (checker : Checker α β) : List Outcome :=
  let suite := List.reverse suite
  let outcomes := List.map checker.check suite
  List.reverse outcomes

public structure Summary where
  passed : Int := 0
  total : Int := 0

def present (outcomes : List Outcome) : IO Summary :=
  let f (acc : Summary) (oc : Outcome) : IO Summary := do
    let pass := if oc.pass then 1 else 0
    let passed := acc.passed + pass
    let total := acc.total + 1
    let () ← IO.println oc.report
    pure { passed, total }
  List.foldlM f ({} : Summary) outcomes

end check
