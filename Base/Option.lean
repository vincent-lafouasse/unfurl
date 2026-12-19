module

public import Base.Thunk

@[inline]
public def Option.okOrElse (opt : Option α) (err : ε) : Except ε α :=
  match opt with
  | .some val => pure val
  | .none => .error err

@[inline]
public def Option.okOrElseLazy (opt : Option α) (g : Thunk ε) : Except ε α :=
  match opt with
  | .some val => pure val
  | .none => .error g.get
