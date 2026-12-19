module

public def either {α : Type} (pred : α → Bool) (pred' : α → Bool) (a : α) :=
  pred a || pred' a
