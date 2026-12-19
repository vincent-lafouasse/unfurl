module

public import Base.Thunk

-- XXX unwrapBoolOr Option Bool ->  Bool -> Bool
-- -- ie hOr
-- XXX unwrapBoolOrLazy Option Bool -> (fallback: Bool) -> Bool
-- -- ie hOrElse

def Option.guardCond (cond : Bool) (b : β) : Option β :=
  if cond then
    .some b
  else
    .none

def Option.guardCondLazy (cond : Bool) (body : Thunk β) : Option β :=
  Option.guardCond cond body.get

def Option.guardPred (a : α) (p : α → Bool) (b : β) : Option β :=
  Option.guardCond (p a) b

def Option.guardPredLazy (a : α) (p : α → Bool) (body : Thunk β) : Option β :=
  Option.guardPred a p body.get

def Option.okOrElse (opt : Option α) (err : ε) : Except ε α :=
  match opt with
  | .some a => pure a
  | .none => .error err

def Option.okOrElseLazy (opt : Option α) (err : Thunk ε) : Except ε α :=
  Option.okOrElse opt err.get

def Option.unwrapBoolOr (opt : Option Bool) (fallback : Bool) : Bool :=
  match opt with
  | .some b => b
  | .none => fallback

def Option.unwrapBoolOrLazy (opt : Option Bool) (fallback : Unit → Bool) : Bool :=
  Option.unwrapBoolOr  opt (fallback ())

instance : HOr (Option Bool) Bool Bool where
  hOr := Option.unwrapBoolOr

instance : HOrElse (Option Bool) Bool Bool where
  hOrElse := Option.unwrapBoolOrLazy
