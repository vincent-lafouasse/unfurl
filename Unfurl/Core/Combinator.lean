module

namespace Combinator

public def either {α : Type} (pred : α → Bool) (pred' : α → Bool) (a : α) :=
  pred a || pred' a

public def both {α : Type} (pred : α → Bool) (pred' : α → Bool) (a : α) :=
  pred a && pred' a

end Combinator
