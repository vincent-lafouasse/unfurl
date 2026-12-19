module

public import Base.Thunk

-- XXX guardCondLazy (cond : Bool) (body : → β) : Option β
-- XXX guardPredLazy (pred : α -> Bool) (body : → β) : Option β
-- XXX okOrElse Option α -> ε -> Except ε α
-- XXX okOrElseLazy Option α -> (→ ε) -> Except ε α
-- XXX unwrapBoolOr Option Bool ->  Bool -> Bool
-- -- ie hOr
-- XXX unwrapBoolOrLazy Option Bool -> (fallback: Bool) -> Bool
-- -- ie hOrElse

def Option.guardPred (p : α → Bool) (b : β) : Option β := sorry

def Option.guardPredLazy (p : α → Bool) (body : Thunk β) : Option β := sorry

def Option.guardCond (cond : Bool) (b : β) : Option β := sorry

def Option.guardCondLazy (cond : Bool) (body : Thunk β) : Option β := sorry

def Option.okOrElse (opt : Option α) (err : ε) : Except ε α := sorry

def Option.okOrElseLazy (opt : Option α) (err_thunk : Thunk ε) : Except ε α := sorry

def Option.unwrapBoolOr (opt : Option Bool) (fallback : Bool) : Bool := sorry

def Option.unwrapBoolOrLazy (opt : Option Bool) (fallback : Unit → Bool) : Bool := sorry

instance : HOr (Option Bool) Bool Bool where
  hOr := Option.unwrapBoolOr

instance : HOrElse (Option Bool) Bool Bool where
  hOrElse := Option.unwrapBoolOrLazy
