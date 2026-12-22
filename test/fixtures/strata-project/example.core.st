program Core;

type Key;
datatype Shape () { Circle(radius : int), Square(side : int) };

const limit : int;
axiom [limitPositive]: int.gt(limit, 0);

function area(s : Shape) : int {
  if Shape..isCircle(s) then int.mul(3, int.mul(Shape..radius(s), Shape..radius(s)))
  else int.mul(Shape..side(s), Shape..side(s))
}

function lookup(m : Map Key int, k : Key) : int { m[k] }

procedure copy<a>(x : a, out y : a)
spec {
  ensures y == x;
}
{
  y := x;
};

procedure sum(n : int, out total : int)
spec {
  requires int.ge(n, 0);
  ensures int.ge(total, 0);
}
{
  var i : int := 0;
  total := 0;
  while (int.lt(i, n))
    invariant int.le(0, i) && int.le(i, n) && int.ge(total, 0)
  {
    total := int.add(total, i);
    i := int.add(i, 1);
  }
  assert [allPositive]: forall j : int :: int.ge(j, 0) ==> int.ge(area(Square(j)), 0);
  call copy(total, out total);
};
