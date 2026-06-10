# Disciminated Unions aka Enums

In Rust discriminated unions are called Enums. Here is a straightforward example:

```rust
enum Shape {
    Rectangle { width: f32, height: f32 },
    Circle { radius: f32 },
    Triangle { base: f32, height: f32 },
}
```

I can use it with `match` statements to pattern match the object type and its fields. `match` needs to be exhaustive, i.e., it must have "arms" for all the variants.

```rust
fn area(shape) -> f32 {
    match shape {
        Shape::Rectangle { width, height } => width * height,
        Shape::Circle { radius } => 3.14 * radius * radius,
        Shape::Triangle { base, height } => 0.5 * base * height,
    }
}
```

The variants of an enum can be tuple like or struct like. 

```rust
// struct like
enum Node<T> {
  DataNode { data: T },
  EmptyNode
}

let n = Node::DataNode { data: 42 };  // named construction
match n {
  Node::DataNode { data } => // impl here,
  Node::EmptyNode => // impl here
}

// tuple like
enum Node<T> {
  DataNode(T),
  EmptyNode
}

let n = Node::DataNode(42);  // positional construction
match n {
  Node::DataNode(x) => // impl here,
  Node::EmptyNode => // impl here
}
```

Tuple like is idiomatic when there's one field, or when the variant is self-describing (`Some(T)`, `Ok(T)`, `Err(E)`). Struct-like when there are multiple fields and names add clarity.

Enums can even have a mixture of structs as tuples.

```rust
// Structs inside enums
struct IpvAddr {...}
struct Ipv6Addr {...}
enum IpAddr {
  V4(IpvAddr),
  V6(Ipv6Addr)
}
```

### Pattern Matching with Non-Enums

Pattern matching isn't restricted to enums only, I can do pattern matching on any value.

```rust
let num = roll_dice();
match num {
  3 => add_fancy_hat(),
  7 => add_fancy_hat(),
  _ => ()
}

// hour_of_day: u16
match hour_of_day {
    0..=21 => Some(5),
    22..=23 => Some(0),
    _ => None,
}

// value: i64
match value.cmp(&0) {
    Ordering::Less => Err(CreationError::Negative),
    Ordering::Equal => Err(CreationError::Zero),
    Ordering::Greater => Ok(Self(value as u64)),
}

match value {
    x if x < 0 => Err(CreationError::Negative),
    0 => Err(CreationError::Zero),
    x => Ok(Self(x as u64)),
}

pub fn sublist(xs: &[i32], ys: &[i32]) -> Comparison {
    match xs.len().cmp(&ys.len()) {
        Ordering::Less if xs.is_sublist_of(ys) => Comparison::Sublist,
        Ordering::Equal if xs == ys => Comparison::Equal,
        Ordering::Greater if ys.is_sublist_of(xs) => Comparison::Superlist,
        _ => Comparison::Unequal,
    }
}
```

### Exhaustive Pattern Matching

```rust
fn foo(x: bool) -> f32 {
    if x {1.2} else {2.1}
}

#[derive(Debug)]
enum Union {
    VariantOne { arg1: String, arg2: u32 },
    VariantTwo { arg1: bool, arg2: String, arg3: f32, arg4: u32},
    VariantThree { arg1: String },
    VariantFour,
    VariantFive { arg1: String, arg2: u32 },
    VariantSix { arg1: bool, arg2: bool }
}

let obj = Union::VariantOne { arg1: String::from("hello"), arg2: 12 };

match obj {
    Union::VariantOne { arg1, arg2 } => {
        arg1.len() as f32 / arg2 as f32
    },
    Union::VariantTwo { arg1, .. } => foo(arg1),
    Union::VariantThree { .. } => 2.718,
    Union::VariantFour => 3.141,
    _ => -1.0
}
```

**Ignoring fields:** In the match I can ignore some or all of the fields using `..` as can be seen for `VariantTwo` and `VariantThree`. Another way to ignore the field value but be explicit about the field names being ignored is to use this syntax: `Union::VariantThree { arg1: _ }`.

**Ignoring Variants:** I can ignore the rest of the variants by using the `_ => //code` syntax. This will still meet the criteria of exhaustive pattern matching. If I want to use the ignored variant in the code block, I can give it a variable name like `other`.

```rust
match obj {
    Union::VariantOne { arg1, arg2 } => {
        arg1.len() as f32 / arg2 as f32
    },
    Union::VariantTwo { arg1, .. } => foo(arg1),
    Union::VariantThree { .. } => 2.718,
    Union::VariantFour => 3.141,
    other => {
        println!("{other:?}");
        -1.0
    }
}
```

### Ownership

Any enum that has movable types will be fully moved when used for matching, i.e., its ownership is transferred to the match block and the object will be unsable outside of the block. If I want to keep using the object after the match, I should match on the reference of the object, not on the object itself.

```rust
enum Msg {
    Text(String),
    Named { title: String, body: String }
}
```

```rust
let m = Msg::Named { title: "Hello".to_string(), body: "World".to_string() };
match m {
  Msg::Named { title, body } => {},  // both fields moved out -> m consumed
  Msg::Text(s) => {}
}
```

```rust
match m {
    Msg::Named { title, body: _ } => {}, // only title moved; but m still consumed
    _ => {}
}
```

```rust
match m {
    Msg::Named { ref title, ref body } => {},  // borrows, m not moved
    _ => {}
}
```

```rust
match &m {
    Msg::Named { title, body } => {},  // m is ref so nothing moved, title and body of type &String
    _ => {}
}
```

### `Option<T>`

Very important union. Ref: https://doc.rust-lang.org/stable/std/option/enum.Option.html

```rust
pub enum Option<T> {
  None,
  Some(T),
}
```

### `if-let` and `let-else`

In the example below, `usefoo1` is a fairly common use case, where if the input is None return some default otherwise process it further. This is even more useful when an enum has a lot of variants and we only care about a single variant. `usefoo1` is using `match` and `usefoo2` is the same logic but using the `if-let` syntax.

```rust
fn usefoo1(val: Option<i32>) -> i32 {
    match val {
        Some(x) => x + 10,
        _ => -1
    }
}

fn usefoo2(val: Option<i32>) -> i32 {
    if let Some(x) = val {
        x + 10
    } else {
        -1
    }
}
```

Another common sub-pattern is when we want to do some lengthy processing of the existing value. We would have to nest it inside the `if` block. See `usefoo3` for an example. To simplify this we can use the `let-else` syntax as shown in `usefoo4`.

```rust
fn usefoo3(val: Option<i32>) -> i32 {
    let x = if let Some(x) = val {
        x
    } else {
        return -1;
    };
    if x < 50 {
        x + 50
    } else {
        x - 50
    }
}

fn usefoo4(val: Option<i32>) -> i32 {
    let Some(x) = val else {
        return -1;
    };
    if x < 50 {
        x + 50
    } else {
        x - 50
    }
}
```

Nested matching when an option wraps another option and so on. Remember `Vec::pop` returns an `Option<T>`.

```rust
// nums: Vec<Option<i32>>
let mut nums = vec![Some(1), Some(2)];

// n: Option<Option<i32>>
let n = nums.pop();

if let Some(Some(num)) = n {
    println!("Contained vaue is {num}");
} else {
    println!("Didn't find anything");
}
```

There is also while-let that will iterate through a collection that yields `Option`s and will terminate once a `None` is yielded.

```rust
let mut stack = vec![1, 2, 3, 4];
while let Some(val) = stack.pop() {
    println!("Popped off {val}");
}
```

```rust
// Option implements PartialEq so I can also do this -
if board.get(row, col) == Some(FLOWER) {
    num_flowers += 1;
}
```

