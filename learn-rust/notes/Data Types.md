# Data Types

Primitive types are called "scalar" types in Rust. These are:

* Integer types: `i8`, `u8`, `i16`, `u16`, etc. till `i128` and `u128`. There also the `isize` which is architecture dependent.
* Floating-Point types: `f32` and `f64`.
* Boolean type: `bool` which has `true` and `false` as values.
* Character type: `char` can take in unicode characters `let c = '🤓';`

In addition there are the so-called "compound" types:

* Tuple type: Fixed number of mixed type elements. 

  ```rust
  let tup: (i32, f64, u8) = (500, 6.4, 1);
  
  // Access elements via destructuring just like Python
  let (x, y, z) = tup;
  
  // Can also use index value but weird syntax
  let five_hundred = x.0;
  ```

* Array type: Fixed number of same type elements. In most cases, I will want to use the vector type which are Rust's dynamic sized arrays. The "primitive" arrays are allocated on the stack because everything about them is known at compile time.

  ```rust
  let a = [1, 2, 3];
  let one = a[0];
  
  let b: [i32; 5] = [1, 2, 3, 4, 5];
  
  let c = [3; 5];
  // c = [5, 5, 5]
  ```

A couple of special types are the "never" type `!` and the unit type `()`. Unit type is the same as Haskell's Unit type, used for functions with side effects that don't return anything. `!` never type is used for functions that never return normally, the control flow never comes back to the caller. A function returns `!` if it:

* Loops forever
* Always panics
* Always exits the process
* Always diverges in some way, e.g., `todo!()`, `unimplemented!()`. 

Consider an expression with branches (`if` or `match`) where one of the branches evalutes to an int and the other panics. 

```rust
if val > 0 {
  sqrt(val)
} else {
  panic!("val must be positive!")
}
```

Because the never type can be co-erced into any other type, this code will compile because `!` will be co-erced into `f32` during compilation. But at runtime it might "return" `!`.

Division works like in C-style languages:

```rust
let x = 5.0/2.0;
// x = 2.5

let x = 5/2;
// x = 2
```

