# Basics

## Conditionals

```rust
let number = 3;
if number > 10 {
  println!("big number");
} else if number > 5 {
  println!("medium number");
} else {
  println!("small number");
}
```

Truthiness style conditionals don't work, the condition has to be `bool`.

```rust
let number = 3;
if num {
  println!("true");
}
// [E0308] Error: mismatched types
```

Using `let` and `if` together to assign a conditional value.

```rust
let cond = true;
let n = if cond { 5 } else { 6 };
// n = 5
```

Because everything is an expression the `if` statement evaluates to a specific value that is then assigned to `n`. I cannot mix and match the data types from the different if branches. `n` was inferred to be of type `i32`, so both branches must return an int.

## Loops

There are three types of loops - `while`, `loop`, `for-in`. The rule of thumb for choosing between `while` and `loop` is to use `while` when I have a clean top-of-loop condition, `loop` when the exit is mid-body, the loop returns a value, or is genuinely infinite.

### `loop`

**Returning a value from inside the loop**

```rust
let result = loop {
  let guess = get_input();
  // this syntax will become clear after learning about discriminated unions
  if let Ok(n) = guess.parse::<i32>() {
    break n * 2;  // loop evaluates to this
  }
};
```

**Do-while / loop-and-a-half pattern**

```rust
loop {
  let line = read_line(); // must run at least once
  if line.is_empty() { break; }  // check happens after work
  process(line);
}
```

**Intentionally infinite loops**

```rust
// this functions returns the "never" type, i.e., it never comes back to the caller
fn run_server() -> ! {
  loop {
    accept_conns();
  }
}
```

**Labeled breaks across nested loops**

```rust
'outer: loop {
  loop {
    if done { break 'outer; }
  }
}
```

### `for-in`

When using `for-in` I need to be aware of the borrow-checker. This is because `for x in iter` will desguar into `IntoIterator::into_iter(iter)`. This means `iter` will be consumed by `into_iter()` method. If `iter` is a movable type, it will not be usable after the for loop ends.

```rust
let xs = [
    String::from("Chocolate Chip"),
    String::from("Snicker Doodle"),
];
// x: String
for x in xs {
    println!("{x}");
}
println!("{}", xs.len());  // ERROR: [E0382]: borrow of moved value: `xs`
```

If instead I use `for x in &iter` it will desguar into `IntoIterator::into_iter(&iter)` where `iter` is merely being borrowed as an immutable reference, so it will still be usable after the for loop ends.

```rust
let xs = [
    String::from("Chocolate Chip"),
    String::from("Snicker Doodle"),
];
// x: &String
for x in &xs {
    println!("{x}");
}
println!("{}", xs.len());
```

Of course if `iter` is a copyable type, then it does not matter which form I use, the `iter` is always usable after the for loop ends.

```rust
let xs = [1, 2, 3];
// x: i32
for x in xs {
    println!("{x}");
}
println!("{}", xs.len());

// x: &i32
for x in &xs {
    println!("{x}");
}
println!("{}", xs.len());
```

In this example, remember that arrays are copyable if the containing types are copyable. It is more common to use the `Vec<T>` type instead of arrays and `Vec<T>` are **not** copyable, regardless of the contained type. They are like `String`, where the pointer and some other static properties like the capacity live on the stack, but the actual data lives on the heap. So for vectors I should always use `&iter` style.

```rust
let xs = vec![1, 2, 3];
// x: i32
for x in xs {
    println!("{x}");
}
println!("{}", xs.len());  // ERROR [E0382]: borrow of moved value: `xs`


// x: &i32
for x in &xs {
    println!("{x}");
}
println!("{}", xs.len());  // Will work
```

I can also use `for x in &mut iter` if I intend on changing the elements of the collection inside the for loop.

```rust
let mut xs = vec![1, 2, 3];
// x: &mut i32
for x in &mut xs {
    *x = (*x) * (*x);
}
println!("{xs:?}");
```

## Functions

```rust
struct Cookie {
    flavor: String,
    calories: i32
}

fn bake(calories: i32) -> Cookie {
    if calories == 200 {
        Cookie { flavor: String::from("Choclate Chip"), calories: 200 }
    } else {
        Cookie { flavor: String::from("Snicker Doodle"), calories: 180 }
    }
}

let cookie = bake(200);
println!("<Cookie(flavor={}, calories={})>", cookie.flavor, cookie.calories);
// println!("<Cookie(flavor={cookie.flavor}, calories={cookie.calories})>")
// Gives an error
```

