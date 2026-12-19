module

public import Base.Thunk

public def Bool.thenSome (cond : Bool) (b : β) : Option β :=
  if cond then
    .some b
  else
    .none

public def Bool.then (cond : Bool) (body : Thunk β) : Option β :=
  if cond then
    .some body.get
  else
    .none
