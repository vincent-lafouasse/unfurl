module

@[inline]
public def String.Slice.pop :=
  flip String.Slice.dropEnd 1

@[inline]
public def String.Slice.popFront :=
  flip String.Slice.drop 1

@[inline]
public def String.pop :=
  flip String.dropEnd 1

@[inline]
public def String.popFront :=
  flip String.drop 1
