module

public import Base.Thunk

public def Bool.thenSome (cond : Bool) (val : α) : Option α :=
  if cond then
    .some val
  else
    .none

public def Bool.then (cond : Bool) (body : Thunk α) : Option α :=
  if cond then
    .some body.get
  else
    .none
