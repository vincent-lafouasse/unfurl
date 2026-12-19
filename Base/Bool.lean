module

public import Base.Thunk

@[inline]
public def Bool.thenSome (val : α) (cond : Bool) : Option α :=
  if cond then
    .some val
  else
    .none

@[inline]
public def Bool.then (f : Thunk α) (cond : Bool) : Option α :=
  if cond then
    .some f.get
  else
    .none
