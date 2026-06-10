# Generic Traits in Rust

## Three paradigms for parameterizing types/behavior

When something needs to vary by type, Rust gives you three orthogonal tools:

1. **Generic struct** — `struct Bag<T>`. The data layout is parameterized. Each instantiation (`Bag<i32>`, `Bag<String>`) is a distinct type.
2. **Generic trait** — `trait Container<T>`. The trait takes a type parameter; one type can implement the trait *multiple times* with different `T`s.
3. **Associated type** — `trait Container { type Item; }`. The trait has a "type slot" each implementer fills in once. A type implements the trait at most once, and `Self` uniquely determines `Item`.

Ask: *"What varies, and who chooses?"*
- Data layout varies → generic struct.
- Behavior varies, one value plays the role for many types → generic trait parameter.
- Behavior varies, each value has one natural answer → associated type.

These compose. The most common shape is **generic struct + trait with associated type** (e.g., `Vec<T>` implementing `Iterator` with `Item = T`).

## Generic Struct

```rust
trait Distinct {
    fn distance(&self, other: &Self) -> f64;
    fn magnitude(&self) -> f64;
}

struct Point<T> {
    x: T,
    y: T,
}
```

Now, how do I implement `Distinct` for different concrete `Point`s corresponding to different numeric types? One beginner friendly way is to implement it for each numeric type separately.

```rust
impl Distinct for Point<f64> {
    fn distance(&self, other: &Point<f64>) -> f64 {
        let diffx = (self.x - other.x).powi(2);
        let diffy = (self.y - other.y).powi(2);
        (diffx + diffy).sqrt()
    }

    fn magnitude(&self) -> f64 {
        (self.x.powi(2) + self.y.powi(2)).sqrt()
    }
}

impl Distinct for Point<i32> {
    fn distance(&self, other: &Point<i32>) -> f64 {
        let diffx = (self.x - other.x).pow(2) as f64;
        let diffy = (self.y - other.y).pow(2) as f64;
        (diffx + diffy).sqrt()
    }

    fn magnitude(&self) -> f64 {
        ((self.x.pow(2) + self.y.pow(2)) as f64).sqrt()
    }
}
```

Now the following will work:

```rust
fn main() {
    let origin = Point { x: 0.0, y: 0.0 };
    println!("{}", origin.magnitude());

    let a = Point { x: 1.0, y: 1.0 };
    println!("{}", origin.distance(&a));

    let p = Point { x: 1, y: 1 };
    let q = Point { x: -1, y: -1 };
    println!("{}", p.distance(&q));

    // ERROR: [E0308]: mismatched types
    let d = origin.distance(&p);
}
```

Now if I had a type contstraint like Haskell's `Numeric`, I could have a single implementation covering all `T`s that implement this constraint (aka trait).

```rust
impl<T: Numeric> Distinct for Point<T> { // impl here }
```

Turns out `num-traits` crate has defined something similar to this, so I can have my implementation be like:

```rust
use num_traits::ToPrimitive;

impl<T: ToPrimitive> Distinct for Point<T> {
    fn distance(&self, other: &Point<T>) -> f64 {
        let diffx = self.x.to_f64().unwrap() - other.x.to_f64().unwrap();
        let diffy = self.x.to_f64().unwrap() - other.x.to_f64().unwrap();
        (diffx.powi(2) + diffy.powi(2)).sqrt()
    }

    fn magnitude(&self) -> f64 {
        let xval = self.x.to_f64().unwrap();
        let yval = self.y.to_f64().unwrap();
        (xval.powi(2) + yval.powi(2)).sqrt()
    }
}
```

But this still does not work for `origin.distance(p)` when `origin` and `p` are different concrete numerical types. In order to make that work, I'll need to change the trait definition.

```rust
trait Distinct<Rhs = Self> {
    fn distance(&self, other: &Rhs) -> f64;
    fn magnitude(&self) -> f64;
}

impl<T, U> Distinct<Point<U>> for Point<T>
where
    T: ToPrimitive,
    U: ToPrimitive,
{
    fn distance(&self, other: &Point<U>) -> f64 {
        let diffx = self.x.to_f64().unwrap() - other.x.to_f64().unwrap();
        let diffy = self.x.to_f64().unwrap() - other.x.to_f64().unwrap();
        (diffx.powi(2) + diffy.powi(2)).sqrt()
    }

    fn magnitude(&self) -> f64 {
        let xval = self.x.to_f64().unwrap();
        let yval = self.y.to_f64().unwrap();
        (xval.powi(2) + yval.powi(2)).sqrt()
    }
}
```

The compiler treats this as a template that generates a concrete impl. for every valid `(T, U)` combination. E.g., fix `T = f64` and let `U` vary:

| Substitution       | Resulting Impl                             |
| ------------------ | ------------------------------------------ |
| `T = f64, U = f64` | `impl Distinct<Point<f64>> for Point<f64>` |
| `T = f64, U = i32` | `impl Distinct<Point<i32>> for Point<f64>` |
| `T = f64, U = u8`  | `impl Distinct<Point<u8>> for Point<f64>`  |
| ...                | ... (one for every `U: ToPrimitive`)       |

This is what enables `origin.distance(p)` to work - its calling the `impl Distinct<Point<i32>> for Point<f64>` implementation. However, now when I call `origin.magnitude()`, the compiler gets confused. Which of the many implementations for `T = f64` should it choose? The brute force way out of this is to specify the implementation like so `<Point<f64> as Distinct<Point<f64>>::magnitude(&origin)`, which is clearly ugly. This surfaces a design flaw in the design of the `Distinct` trait where I had `magnitude` be in the trait with `Rhs` even though it did not use `Rhs`. Ideally a method should live in the trait whose type parameters it actually uses. The right fix here would be to refactor `magnitude` out in its own trait.

## Generic parameter vs. associated type — the key difference

```rust
// Generic parameter: many impls per Self allowed.
trait Container<T> { fn put(&mut self, item: T); }
impl Container<i32>    for Bag { /* ... */ }
impl Container<String> for Bag { /* ... */ }   // OK

// Associated type: exactly one impl per Self.
trait Container { type Item; fn put(&mut self, item: Self::Item); }
impl Container for Bag { type Item = i32; /* ... */ }
// A second `impl Container for Bag` would be a duplicate-impl error.
```

Trade-off:
- **Associated type** → better inference, cleaner call sites, but only one answer per `Self`.
- **Generic parameter** → flexible (multiple impls), but call sites may need fully-qualified syntax (UFCS) to disambiguate.

## Worked example — generic trait

```rust
trait Container<T> {
    fn put(&mut self, item: T);
    fn count(&self) -> usize;
}

struct Bag {
    ints: Vec<i32>,
    strings: Vec<String>,
}

impl Container<i32> for Bag {
    fn put(&mut self, item: i32) { self.ints.push(item); }
    fn count(&self) -> usize { self.ints.len() }
}

impl Container<String> for Bag {
    fn put(&mut self, item: String) { self.strings.push(item); }
    fn count(&self) -> usize { self.strings.len() }
}

fn main() {
    let mut bag = Bag { ints: vec![], strings: vec![] };
    bag.put(42);                       // dispatches via argument type
    bag.put(String::from("hi"));

    // count() is ambiguous — UFCS required:
    let n = <Bag as Container<i32>>::count(&bag);
}
```

`Bag` is a single non-generic struct wearing two "hats." Argument-driven dispatch handles `put`; method calls with no disambiguating argument need UFCS.

## Real-world example — `From<T>`

`From<T>` is a generic trait because one type may want to be constructible from many sources:

```rust
#[derive(Debug)]
struct Money { cents: u64 }

impl From<u32> for Money {
    fn from(dollars: u32) -> Self { Money { cents: (dollars as u64) * 100 } }
}
impl From<(u32, u32)> for Money {
    fn from((d, c): (u32, u32)) -> Self { Money { cents: (d as u64) * 100 + (c as u64) } }
}
impl From<f64> for Money {
    fn from(dollars: f64) -> Self { Money { cents: (dollars * 100.0).round() as u64 } }
}

let a: Money = Money::from(5u32);
let b: Money = Money::from((10u32, 50u32));
let c: Money = 7u32.into();   // From<T> for U auto-gives Into<U> for T
```

## Real-world example — `Add<Rhs>`

`Add` mixes both paradigms — generic parameter for the partner type, associated type for the output:

```rust
pub trait Add<Rhs = Self> {
    type Output;
    fn add(self, rhs: Rhs) -> Self::Output;
}
```

`Rhs = Self` is a default type parameter — that's why `i32 + i32` "just works."

```rust
use std::ops::Add;

#[derive(Debug, Clone, Copy)]
struct Vector2 { x: f64, y: f64 }

impl Add for Vector2 {                      // Vector + Vector
    type Output = Vector2;
    fn add(self, rhs: Vector2) -> Vector2 {
        Vector2 { x: self.x + rhs.x, y: self.y + rhs.y }
    }
}

impl Add<f64> for Vector2 {                 // Vector + scalar
    type Output = Vector2;
    fn add(self, rhs: f64) -> Vector2 {
        Vector2 { x: self.x + rhs, y: self.y + rhs }
    }
}

impl Add<Vector2> for f64 {                 // scalar + Vector
    type Output = Vector2;
    fn add(self, rhs: Vector2) -> Vector2 {
        Vector2 { x: self + rhs.x, y: self + rhs.y }
    }
}

let v = Vector2 { x: 1.0, y: 2.0 };
let w = Vector2 { x: 10.0, y: 20.0 };
let _ = v + w;     // Add for Vector2
let _ = v + 5.0;   // Add<f64> for Vector2
let _ = 5.0 + v;   // Add<Vector2> for f64
```

Notes:
- `+` is sugar for `Add::add`; the compiler picks the impl based on both operand types.
- Symmetry isn't automatic: `Vector + f64` and `f64 + Vector` need two separate impls on two different `Self` types.
- The **orphan rule** would forbid `impl Add<Vector2> for f64` if both `Add` and `f64` were foreign; it's allowed here because `Vector2` is local.

## When to reach for which

- One type, many "build me from X" sources → generic trait (`From<T>`).
- One type, many "combine me with X" partners → generic trait (`Add<Rhs>`, `PartialEq<Rhs>`).
- One natural inner type per implementer → associated type (`Iterator::Item`, `Deref::Target`).
- The data itself is parameterized → generic struct (`Vec<T>`, `HashMap<K, V>`).
