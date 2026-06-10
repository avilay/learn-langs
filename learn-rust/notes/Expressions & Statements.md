# Expressions & Statements

Almost everything in Rust is an expression. Things like `if/else`, `match`, `loop`, blocks `{}`, etc. are all expressions and will evaluate to something. Blocks will evaluate to the last expression they contain. Things like `fn`, `trait`, `let`, etc. are statements. Any expression that is followed by a `;` has its evaluated value thrown away. 

* `10` is an expression, evaluates to 10.
* `10;` is an expression statement, an expression whose value has been discarded.
* `let x = 10` is a statement, it is syntactically incomplete without a `;` at the end.
* `let x = 10;` is a complete `let` statement.

A block `{}` scope will evaluate to the last expression it contains. Of course if the last expression was followed by a `;`, the containing block will evaluate to `()` which is simiilar to Haskell's `Unit ()` type.

* `let a = { 1 + 2 };` the block will evaluate to 3 and that is what goes to the `let` statement resulting in `a = 3`. Note, the `let` statement has to end with a `;`.
* `let b = { 1 + 2; };` the block will evaluate to `()` because of the semicolon after 2, resulting in `b = ()`.
* `let c = { let x = 5; x };` will result in `c = 5`.

The never type is sort of an exception to this rule, because it never returns anything, it does not matter if it is followed by a `;` or not. In the example below, both forms are valid.

```rust
fn bail() -> ! {
  panic!("KA-BOOM!")  // no semicolon
}

fn bail() -> ! {
  panic!("KA-BOOM!");  // with semicolon
}
```

There does exist the `return` keyword. The convention is to use it for bailing out early, but use expressions as the final return value.

```rust
fn foo(x: i32) {
  if x < 0 {
    // early return has ;
    return 0;
  }
 	let y = x + 10;
  
  // value of the last expression with no ; at the end is returned
  sqrt(y)
}
```

