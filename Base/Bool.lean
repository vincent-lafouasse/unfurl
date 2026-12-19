module

public import Base.Thunk

@[inline]
public def Bool.thenSome (cond : Bool) (val : α) : Option α :=
  if cond then
    .some val
  else
    .none

@[inline]
public def Bool.then (cond : Bool) (f : Thunk α) : Option α :=
  if cond then
    .some f.get
  else
    .none
