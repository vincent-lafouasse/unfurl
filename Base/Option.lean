module

public import Base.Thunk

public def Option.okOrElse (opt : Option α) (err : ε) : Except ε α :=
  match opt with
  | .some a => pure a
  | .none => .error err

public def Option.okOrElseLazy (opt : Option α) (err : Thunk ε) : Except ε α :=
  match opt with
  | .some a => pure a
  | .none => .error err.get
