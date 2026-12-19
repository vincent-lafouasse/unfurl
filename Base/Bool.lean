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

@[inline]
public def Bool.okOr (err : ε) (cond : Bool) : Except ε Unit :=
  if cond then
    pure ()
  else
    .error err

@[inline]
public def Bool.okOrElse (g : Thunk ε) (cond : Bool) : Except ε Unit :=
  if cond then
    pure ()
  else
    .error g.get
