# Error Handling

To throw a "runtime" error that non-recoverable use the `panic!(msg)` macro.

```rust
fn main() {
    panic!("KA-BOOM! Something went wrong!");
}
```

As mentioned elsewhere, it does not matter whether we put a semicolon at the end of the panic statement or not because it "returns" a never type.

Rust does not have structured error handling, meaning no try-catch blocks. Errors are propagated through the use of `Result<T, E>` or the `Option<T>` types.

```rust
enum Option<T> {
    None,
    Some(T),
}

enum Result<T, E> {
   Ok(T),
   Err(E),
}
```

I can do standard pattern matching to handle errors:

```rust
use std::fs::File;

fn main() {
    let greeting_file_result = File::open("hello.txt");

    let greeting_file = match greeting_file_result {
        Ok(file) => file,
        Err(error) => panic!("Problem opening the file: {error:?}"),
    };
}
```

Or a more detailed match based on different types of errors:

```rust
use std::fs::File;
use std::io::ErrorKind;

fn main() {
    let greeting_file_result = File::open("hello.txt");

    let greeting_file = match greeting_file_result {
        Ok(file) => file,
        Err(error) => match error.kind() {
            ErrorKind::NotFound => match File::create("hello.txt") {
                Ok(fc) => fc,
                Err(e) => panic!("Problem creating the file: {e:?}"),
            },
            _ => {
                panic!("Problem opening the file: {error:?}");
            }
        },
    };
}
```

If I want to panic in the error case, I can use the `unwrap()` or the `expect(msg)` methods. The `unwrap()` method will extract the value out of the `Ok` or the `Some` variant if they exist, or will panic if the type is `Err` or the `None` variant. The `expect(msg)` method does the same, except that it will let us print a custom panic message. In the below examples, `str::find()` returns an `Option<usize>` and `str::parse()` returns a `Result<F, E>` where `F: FromStr`.

```rust
let tp = String::from("Avilay Parekh");
let idx = tp.find("xyz").expect("Unable to find xyz");
// will panic with the message Unable to find xyz
```

```rust
let tp = "haha";
let num: i32 = tp.parse().unwrap();
// will panic
```

There are a few flavors of `unwrap` that don't panic and have much more ergonomic error handling than `match`. `unwrap_or` will take a default value to return in case of error/none.

```rust
let tp = "haha";
let num: i32 = tp.parse().unwrap_or(0);
// num = 0
```

`unwrap_or_else()` takes a function that is evaluated only if the result is errorneous.

```rust
let greeting_file = File::open("hello.txt").unwrap_or_else(|error| {
    if error.kind() == ErrorKind::NotFound {
        File::create("hello.txt").unwrap_or_else(|error| {
            panic!("Problem creating the file: {error:?}");
        })
    } else {
        panic!("Problem opening the file: {error:?}");
    }
});
```

This has the same functionality as the earlier example with `match`, but is much more ergonomic.

### Error Propagation

If a function returns a `Result<T, E>` or an `Option<T>`, it can propagate the errors from any other functions it itself calls that also return `Result<T, E>` or `Option<T>`.

Lets take the following function written using `match` and successively rewrite it with error propagation:

```rust
use std::fs::File;
use std::io::{self, Read};

fn read_username_from_file() -> Result<String, io::Error> {
    let username_file_result = File::open("hello.txt");

    let mut username_file = match username_file_result {
        Ok(file) => file,
        Err(e) => return Err(e),
    };

    let mut username = String::new();

    match username_file.read_to_string(&mut username) {
        Ok(_) => Ok(username),
        Err(e) => Err(e),
    }
}
```

The associated method `File::open()` returns `Result<File, Error>` and method `read_to_string()` returns `Result<String, Error>`, so both must be handled. By suffixing the method call with a `?` I can return the error if it occurs, or proceed to the next line.

```rust
fn read_username_from_file() -> Result<String, io::Error> {
    let mut username_file = File::open("hello.txt")?;
    let mut username = String::new();
    username_file.read_to_string(&mut username)?;
    Ok(username)
}
```

While this looks similar to the `match` example above, the big difference is that it should be possible to convert the error type returned by the inner function (`open` or `read_to_string`) to the error type returned by the calling function. In this case both the inner functions and the calling function all return `io::Error` so it is all good. This conversion is implemeted using the `From<T>` trait as seen in the generic traits section. If I had designed my `read_username_from_file` function to return a custom error struct `UserNameError`, then I'd have to implement `impl From<io::Error> for UserNameError {//}` to convert `io::Error` to `UserNameError`.

I can chain multiple such functions together. 

```rust
fn read_username_from_file() -> Result<String, io::Error> {
    let mut username = String::new();
    File::open("hello.txt")?.read_to_string(&mut username)?;
    Ok(username)
}
```

It can be seen in this example that `?` is Rust's answer to Monads bind operator, but only for `Result<T, E>` and `Option<T>`.

Of course, in real life this functionality is so common that it is provided in an out-of-box method 

```rust
use std::fs;
use std::io;

fn read_username_from_file() -> Result<String, io::Error> {
    fs::read_to_string("hello.txt")
}
```

All of this will also work when the functions are returning `Option<T>`. But I cannot mix and match functions that return `Result<T, E>` and `Option<T>` both.

## Worked Out Example

```rust
use std::error::Error;
use std::fmt;

#[derive(PartialEq, Debug)]
enum CreationError {
    Negative,
    Zero,
}

// This is required so that `CreationError` can implement `Error`.
impl fmt::Display for CreationError {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        let description = match *self {
            CreationError::Negative => "number is negative",
            CreationError::Zero => "number is zero",
        };
        f.write_str(description)
    }
}

impl Error for CreationError {}

#[derive(PartialEq, Debug)]
struct PositiveNonzeroInteger(u64);

impl PositiveNonzeroInteger {
    fn new(value: i64) -> Result<PositiveNonzeroInteger, CreationError> {
        match value {
            x if x < 0 => Err(CreationError::Negative),
            0 => Err(CreationError::Zero),
            x => Ok(PositiveNonzeroInteger(x as u64)),
        }
    }
}

fn main() -> Result<(), Box<dyn Error>> {
    let pretend_user_input = "42";
    let x: i64 = pretend_user_input.parse()?;
    let output = PositiveNonzeroInteger::new(x)?;
    println!("output={:?}", output);
    Ok(())
}
```

This particular use case for boxes is for when you want to own a value and you care only that it is a type which implements a particular trait. To do so, the `Box` is declared as of type `Box<dyn Trait>` where `Trait` is the trait the compiler looks for on any value used in that context. 
