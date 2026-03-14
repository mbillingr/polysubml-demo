
type Foo = {x:int};

let x: Foo = {x=42; y=123};

print x.x;
print x.y  // expected error
