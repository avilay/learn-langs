# Ownership

### `Copy` & `Drop`

Data types either implement the "copy" semantics or the "move" semantics. Usually data allocated on the stack follows "copy" and data allocated on the heap follows "move". 

With copy semantics both the old and new values are valid at the same time.

<img src="./imgs/copy_semantics.png" alt="copy" style="zoom:80%;" />

This can be tested as follows -

```rust
fn main() {
  let x = 42;
  let y = x;
  println!("{x} {y}");
}
```

With move semantics, the old value goes away -

<img src="./imgs/move_semantics.png" alt="copy" style="zoom:80%;" />

The `String` type has a bunch of properties like its length, its capacity, etc. that are all allocated on the stack. The actual data is allocated on the heap. When I assign `y`, then the actual data is not copied, rather its ownership is "moved" from `x` to `y`. After this call, `x` can never be used again. Its like I called `del x` (in Python terms). This is so that the Rust runtime will know which memory location to clean up. When `y` goes out of scope, Rust runtime will clean up its memory. If `x` were also valid, then Rust would've tried to free up the memory twice. This can be tested as follows -

```rust
fn main() {
    let name = String::from("Avilay");
    let name2 = name;
    println!("{name} {name2}"); --> this will raise a compile error
}
```

Of course even copyable types will have their memory cleaned up when the variable goes out of scope. 

```rust
{
  let x = 10;
  let y = x;
}
// Both x and y memory is cleaned up
```

The difference between `i32` and `String` is that there is some extra work to be done, aka reclaiming the heap memory when `String` variables go out of scope.

Types that are copyable implement the `Copy` trait (aka interfaces covered later). A type is `Copy` if duplicating its bits is a valid duplication of the value. That works when the value is *entirely self-contained in its own memory*, no external resources, no heap buffers, no file handles, nothing that would need to be cleaned up afterwards. The standard library implements `Copy` for:

* All primitive numeric types (`i32`, `f64`, `bool`, `char`, etc.)
* Shared references `&T` (copying reference creates another borrow)
* Tuples and arrays of `Copy` types, e.g., `(i32, i32)`, `[i32; 5]`, etc. But if the underlying type does not implement copy semantics, the tuple/array will also not be copyable. A `[String, String]` is not copyable because of `String`.

 It is a "marker" trait, i.e., there are no specific methods that the implementing type has to implement. Its only job is to signal to the compiler that the implementing type can be duplicated by bit-copy. The compiler then changes its behavior at assignment, function call, and pattern-match sites and simply runs the equivalent of `memcopy`, no user defined code is run at all.

Any type that does not sepcifically opt-in to `Copy` will follow move semantics by default. This is a compile time property enforced by the borrow-checker. By default no user defined code runs at move time, its purely a bookkeeping rule about which bindings the compiler will let you read from.

```rust
struct Token(i32);

let tok1 = Token(11);
let tok2 = tok1;  // Value got moved
println!("{tok1}");  // ERROR[E0382] Error: borrow of moved value: `tok1`
```

This struct will follow the move semantics because I have not marked it with `Copy`. However, unlike this example, most types that are not copyable usually using some resources like file handles, heap memory buffers, etc. which must be cleaned up after they are moved. This is user-defined code that the runtime must run. This code is defined via the `Drop` trait. Most moveable types will implement this trait.

```rust
pub trait Drop {
  fn drop(&mut self);
}
```

The compiler will automatically call `drop()` method when the values are moved, I never have to call in user-code. After this code is run, the compiler will run the `drop()` method on all the droppable fields in my struct recursively. This means that for most everyday use types, I don't have to implement the `Drop` trait myself. If my type is made up of droppable fields, they will be automatically dropped by the compiler upon move.

```rust
struct Cookie {
  flavor: String,
  calories: i32
}
```

Lets walk through this example step-by-step. I have not marked it with `Copy` so it is not copyable. In fact because of the `String` attribute, even if I try, the compiler will not let me make this copyable. I have not implemented `Drop` either, but when the ~~ownership is moved~~ object goes out of scope, the int field on the stack will get cleaned up any way. The string field is droppable, so the compiler will call `flavor.drop()` to reclaim the heap, and the `String` part on the stack gets cleaned up anyway as the stack unwinds. So I did not have to implement `Drop` on it.

### `Clone`

 `Copy` and `Drop` are mutually exclusive by design. If a type needs custom cleanup, then bit copying produces two values that both think they own the same resource - exactly the double-free bug that Rust is trying to prevent. If in addition to the move semantics, I want my type to offer "deep copy" semantics as well, where the heap is also copied and the new pointer will point to the new heap, I have to implement the `Clone` trait.

```rust
pub trait Clone: Sized {
  fn clone(&self) -> Self;
  fn clone_from(&mut self, source: &Self) { 
    // default impl
  }
}
```

Common types like `String`, `Vec<T>`, etc. implement both `Drop` and `Clone`. 

Anything that is copyable is also cloneable. This is why Rust mandates this at the type system by making `Clone` a supertrait of `Copy`, this is how `Copy` is defined:

```rust
pub trait Copy: Clone {}
```

So anything that is marking itself as `Copy` must also implement `Clone`. To make this easy, there is a default implementation of `Clone::clone()` for copyable types: 

```rust
fn clone(&self) -> Self { *self }
```

and I can easily get this implementation by using the `#[derive(Clone)]` decorator.

```rust
#[derive(Copy, Clone)]
struct Point { x: i32, y: i32 }
```

### Borrowing

Instead of a full-on copy or move, a variable can borrow another variable by using a reference. A reference’s scope starts from where it is introduced and continues through the last time that reference is used. The reference is very similar to a C pointer, except instead of pointing to the actual data in the heap, it points to the accompanying structure on the stack.

![ref](./imgs/ref.png)

This way all the dot-methods on `String` that were available to `x` are also available to `y`. Now I can pass `y` to another function and still use `x` after that.

```rust
fn main() {
    let x = String::from("Avilay");
    let y = x; --> x got moved to y
    let n = x.len(); --> compiler error, I cannot use x any more
    println!("{y}");
}
```

```rust
fn main() {
    let x = String::from("Avilay");
    let y = &x; --> y is only borrowing x so everything works. y is of type &String.
    println!("{x}");
    println!("{y}");
}
```

There is distinction to be made in whether the binding is mutable or not, and whether the reference (borrowing) is mutable or not.

```rust
// binding is immutable, reference is also immutable
let refval = &orig;

// binding is mutable, reference continues to be immutable
let mut refval = &orig;

// binding is immutable, reference is mutable
let refval = &mut orig;

// binding is mutable, and so is the reference
let mut refval = &mut orig;
```

### Binding

For the most part, the borrow checker concerns itself with the mutability of the reference. The mutability of the binding simply determines whether the variable can bind to another value or not.

```rust
let refval = &orig;
refval = &neworig;  // ERROR: cannot assign twice to immutable variable `refval`
```

This is the same error I'd get when I make any immutable binding point to a different value. We saw this before as well.

Binding and reference are two orthgonal concepts:

* axis 1 - the binding: "can I mutate *this variable*?"
* axis 2 - the reference: "does *reference* grant mutation right?"

| Declaration         | Reassign the variable? | Mutate through it? |
| ------------------- | ---------------------- | ------------------ |
| `let x: &T`         | ❌                      | ❌                  |
| `let mut x: &T`     | ✅                      | ❌                  |
| `let x: &mut T`     | ❌                      | ✅                  |
| `let mut x: &mut T` | ✅                      | ✅                  |

### Reference

All the interesting borrow checker semantics flow from whether the reference itself is mutable or not. There are four distinct cases here:

|                         | Immutable Value       | Mutable Value                                                |
| ----------------------- | --------------------- | ------------------------------------------------------------ |
| **Immutable Reference** | (1) multiple possible | (2) multiple possible<br />cannot mutate orig<br />cannot take another mutable ref |
| **Mutable Reference**   | (3) is ERROR          | (4) exclusive lock                                           |

(1) is 

```rust
let orig = String::from("APTG");
let refval = &orig;
```

I can have as many immutable references to an immutable value as I want. I don't need to worry about the scope of the reference variable.

(2) is 

```rust
let mut orig = String::from("APTG");
let refval = &orig;  // refval type is &String
```

Here even though the original value is mutable, I have taken an immutable reference to it. While this immutable reference is in scope, I cannot mutate the original value, or in any way take another mutable reference.

```rust
orig.push_str("Avilay"); // [E0502] Error: cannot borrow `orig` as mutable because it is also borrowed as immutable

let r2 = &mut orig; // Same error
```

I can still take as many immutable references as I want.

(3) is

```rust
let orig = String::from("APTG");
let refval = &mut orig;  // ERROR: cannot borrow `orig` as mutable, as it is not declared as mutable
```

(4) is

```rust
let mut orig = String::from("APTG");
let refval = &mut orig;  // refval type is &mut String
```

With this `refval` has exclusive access to `orig` for the duration of its scope. No other references, either mutable or immutable can be obtained. Even calling `orig.len()`, where `orig` is passed in as an immutable reference, is not allowed until `refval` is out of scope.

```rust
let x = orig.len();
println!("{refval}");
// [E0502] Error: cannot borrow `orig` as immutable because it is also borrowed as mutable

let r2 = &orig;
println!("{refval}")
// Same error

let r2 = &mut orig;
println!("{refval}");
// [E0499] Error: cannot borrow `orig` as mutable more than once at a time
```

### Deref Operator `*`

With a mutable reference, I can use the deref operator to change the value of the original object. 

```rust
let mut x = 10;
let xref = &mut x;
*xref = 20;
println!("{x}");  // x will be 20
```

The semantics of the deref operator are same as that in C, `*xref` gives me the object pointed to by the pointer `xref`. I can think of `xref` as the pointer to the object.

When the variable is a reference to a struct, I don't have to use the deref operator to make changes. With the `.` usage, Rust compiler will automatically deref the variable, to as many levels as needed, and reach the field or the method.

```rust
let mut cookie = Cookie {
    flavor: String::from("Chocolate Chip"),
    calories: 200,
};
// cookiref: &mut Cookie
let cookieref = &mut cookie;
cookieref.calories = 180;
// (*cookieref).calories = 180; --> syntactically correct but not needed
```

```rust
let mut cookie = Cookie {
    flavor: String::from("Chocolate Chip"),
    calories: 200,
};
let mut cookieref = &mut cookie;
// cookieref2: &mut &mut Cookie
let cookieref2 = &mut cookieref;
cookieref2.calories = 180;  // still works with 2 levels of derefs
println!("{cookie:?}");
```

Automatic dereffing will not work if it is needed on the LHS though, there I'll have to explicitly use the deref operator.

```rust
let mut cookie = Cookie {
    flavor: String::from("Chocolate Chip"),
    calories: 200,
};
let cookieref = &mut cookie;
*cookieref = Cookie {
    flavor: String::from("Snicker Doodle"),
    calories: 220,
};
println!("{cookie:?}");
```

`cookie` will point to the new Snicker Doodle cookie, and the older Chocolate Chip cookie will be dropped.

The default implementation of `clone()` for copyable is using the deref operator on the RHS:

```rust
fn clone(&self) -> Self { *self }
```

Here it seems that it is simply returning the actual object without any copying. But this is not what is happening. In this special case where the type is copyable, this syntax actually does a bitwise copy. This has something to do with *place expressions* vs. *value expressions* but I don't understand this nuance just yet. This is similar to when we use the deref operator on the RHS in C:

```c
int x = 10;
int *y = &x;
int z = *y;  // z will have a copy of the value pointed to by y
```

```rust
let x = 10;
let y = &x;
let z = *y;  // z will have a copy of the value pointed to by y
```