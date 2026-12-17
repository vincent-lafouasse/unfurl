module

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

public instance [ToString ε] [ToString α] : ToString (Except ε α) where
  toString ex :=
    match ex with
    | .ok a => s!"Ok {a}"
    | .error err => s!"Err {err}"
