# Generics, Lifetimes, and Traits

## Generics

See the learn_generics project.

## Lifetimes

See the learn_lifetime project.

## Traits

```rust 
use std::iter::zip;

trait Distinct {
    fn distance(&self, other: &Self) -> f64;
    fn magnitude(&self) -> f64;
}

struct Point {
    x: f64,
    y: f64
}

impl Distinct for Point {
    fn distance(&self, other: &Point) -> f64 {
        ((self.x - other.x).powf(2 as f64) + (self.y - other.y).powf(2 as f64)).sqrt()
    }

    fn magnitude(&self) -> f64 {
        (self.x.powf(2 as f64) + self.y.powf(2 as f64)).sqrt()
    }
}


impl Distinct for String {
    fn distance(&self, other: &String) -> f64 {
        if self.len() != other.len() {
            return -1 as f64;
        }
        let mut dist = 0;
        for (letter1, letter2) in zip(self.chars(), other.chars()) {
            if letter1 != letter2 {
                dist += 1;
            }
        }
        dist as f64
    }

    fn magnitude(&self) -> f64 {
        self.len() as f64
    }
}

fn are_close<T: Distinct>(first: &T, second: &T) -> bool {
    first.distance(second) <= 1.0
}

fn total_magnitude(first: &impl Distinct, second: &impl Distinct) -> f64 {
    first.magnitude() + second.magnitude()
}

let origin = Point {x: 0.0, y: 0.0 };
let a = Point { x: 1.0, y: 1.0 };
println!("{} {}", origin.magnitude(), origin.distance(&a));

let name1 = String::from("Avilay");
let name2 = String::from("avilay");
println!("{} {}", name1.magnitude(), name1.distance(&name2));

println!("{}", are_close(&origin, &a));

println!("{}", are_close(&name1, &name2));

// let c3 = are_close(&name1, &origin);  ERROR: [E0308] Error: mismatched types

println!("{}", total_magnitude(&name1, &origin));
```

There are three ways to specify type bounds on generic functions, all of which are equivalent.

```rust
fn first<T: Clone>(arg1: &T, arg2: &T) {...}
fn second(arg1: &impl Clone, arg2: &impl Clone) {...}
fn third(arg: T) where T: Clone {...}
```

In `first` the two arguments must of the same type which implements the `Clone` trait, in `second` the two arguments can be of two different types as long as they both implement `Clone`. `third` is useful when the trait bounds get too long where the inline form hurts readability.

```rust
fn third(arg: T) where T: Clone + Debug + Send + 'static {...}
```

### Orphan Rule

The orphan rule is Rust's coherence constraint on trait impls. The simplfied version says:

> You can implement a trait for a type only if either the trait or the type is defined in your current trait.

If both the trait and the type come from *other* crates, the impl is "orphaned" - it has no parent crate that owns it. Rust forbids this. The goal for this rule is to ensure that there is exactly *one* impl in the entire compiled program. No ambiguity about which `Display for String` is in effect. Without the orphan rule this confusing scenario is possible:

* Crate A defines `trait Serialize`.
* Crate B defines `struct User`.
* Crate C writes `impl Serialize for User` one way.
* Crate D writes `impl Serialize for User` another way.
* My code depends on both C and D => confusion ensues.

The orphan rule prevents this by ensuring that the impls live with something that the implementor owns, If I want `Serialize for User`, either I need to own `Serialize` or I need to own `User`.

```rust
// trait Foo - local
// struct Bar - local
impl Foo for Bar { }  // Allowed

// trait Display (std) - foreign
// struct MyType - local
impl Display for MyType { }  // Allowed

// trait MyTrait - local
// struct String (std) - foreign
impl MyTrait for String { }  // Allowed - this is how I can add functionality to String

// trait Display (std) - foreign
// struct String (std) - foreign
impl Display for String { }  // ERROR - orphan rule violated
```

If I really need to add a foreign impl to a foreign type, I can wrap the foreign type in my own wrapper type and impl the foreign trait for that.

### Generic Traits

See [generic_traits](./generic_traits.md)

