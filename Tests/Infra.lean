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
