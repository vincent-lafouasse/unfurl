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
variable {α : Type u} [ToString α]
variable {β : Type u} [BEq β] [ToString β]
variable (c : Case α β) (run : α → β) (report : Case α β → β → String)

def check : Outcome :=
  let actual := run c.input
  let name := c.name
  let pass := c.expected == actual
  let report := report c actual
  { name, pass, report }

end check
