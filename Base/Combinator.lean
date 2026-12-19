module

namespace Combinator

public def either {α : Type} (pred : α → Bool) (pred' : α → Bool) (a : α) :=
  pred a || pred' a

public def both {α : Type} (pred : α → Bool) (pred' : α → Bool) (a : α) :=
  pred a && pred' a

public protected def not {α : Type} (pred : α → Bool) (a : α) :=
  not (pred a)

end Combinator
