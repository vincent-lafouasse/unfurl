module

public import Base.Thunk

public def Option.guardCond (cond : Bool) (b : β) : Option β :=
  if cond then
    .some b
  else
    .none

public def Option.guardCondLazy (cond : Bool) (body : Thunk β) : Option β :=
  if cond then
    .some body.get
  else
    .none

public def Option.guardPred (a : α) (p : α → Bool) (b : β) : Option β :=
  Option.guardCond (p a) b

public def Option.guardPredLazy (a : α) (p : α → Bool) (body : Thunk β) : Option β :=
  Option.guardCondLazy (p a) body

public def Option.okOrElse (opt : Option α) (err : ε) : Except ε α :=
  match opt with
  | .some a => pure a
  | .none => .error err

public def Option.okOrElseLazy (opt : Option α) (err : Thunk ε) : Except ε α :=
  match opt with
  | .some a => pure a
  | .none => .error err.get

public def Option.unwrapBoolOr (opt : Option Bool) (fallback : Bool) : Bool :=
  match opt with
  | .some b => b
  | .none => fallback

public def Option.unwrapBoolOrLazy (opt : Option Bool) (fallback : Unit → Bool) : Bool :=
  match opt with
  | .some b => b
  | .none => fallback ()

public instance : HOr (Option Bool) Bool Bool where
  hOr := Option.unwrapBoolOr

public instance : HOrElse (Option Bool) Bool Bool where
  hOrElse := Option.unwrapBoolOrLazy
