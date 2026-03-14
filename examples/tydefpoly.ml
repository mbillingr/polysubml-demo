
type Foo t = {z: t; s: t->t};

let x: (Foo int) = {z=0; s=fun n->n+1};

type Nat = rec N = [`Z {} | `S N];

let y: (Foo Nat) = {z=`Z {}; s=fun n -> `S n};

print x.s x.s x.s x.z;
print y.s y.s y.s y.z;

type List t = rec L = [`Nil {} | `Cons t * L];

let rec len = fun (type t) (lst: (List t)) : int -> match lst with | `Nil _ -> 0 | `Cons (_, xs) -> 1 + len xs;

print len `Cons(1, `Cons(1, `Cons(1, `Nil {})))
//print x.y  // expected error
