module

public instance {α : Type} : Coe (Unit → α) (Thunk α) where
  coe := Thunk.mk
