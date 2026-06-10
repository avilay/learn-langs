# Quickstart

## Cargo Projects

To start a new project -

```shell
cargo new hello_world
```

This will create the following directory structure -

```
hello_world
  src
    main.rs
  Cargo.toml
```

To build a project -

```shell
cd hello_world
cargo build
```

This will create a debug build inside a newly created `target` directory along with a bunch of artifacts. The executable will be in `hello_world/target/debug/hello_world`. 

To build a release version of the project -

```
cd hello_world
cargo build --release
```

This will create a `hollo_world/target/release/hello_world`. 

I can run the executable after building or I can build and run in the same command -

```shell
cd hello_world
cargo run
```

Another nifty command is `cargo check` which checks whether everything compiles without actually building anything. Useful in dev iteration. Hopefully is integrated with rust-analyzer extension in VS Code.

`cargo` is very similar to `uv` with a lot of the same CLI options.

* `cargo add <pkg>` to add a package to the local Cargo.toml.
  * `cargo add serde@1.0.0` to add exact version 
  * `cargo add serde@^1.0.0` to add compatible (>=1.0.0, <2.0.0) — default behavior
  * `cargo add serde@~1.0.0` patch-level (>=1.0.0, <1.1.0) 
  * `cargo add serde@>=1.0,<1.5` range
* `cargo remove <pkg>` to remove a package from the local Cargo.toml.

To install an executable or otherwise binary package, I don't need to be inside a rust project directory, there is no Cargo.toml needed. I can just do `cargo install <pkgname>`. This will install the executable in the `~/.cargo/bin` directory.

## REPL & Jupyter

This capability is given by the `evcxr` package. It comes in the REPL version as well as the Jupyter version. For the REPL do `cargo install evcxr_repl` and then run `evcxr` from the terminal. For Jupyter install the cargo package and the jupyter kernel with:

```shell
cargo install evcxr_jupyter
evcxr_jupyter --install
```

I can also use the [Rust Playground](https://play.rust-lang.org) for a browser based environment. This is great for sharing code snippets.

## Disable Compiler Warnings

`unused` is an umbrella lint group: `unused_variables`, `dead_code`, `unused_imports`, `unused_mut` are the more specific ones.

* Per item: silence a particular struct, function, variable, etc.

  ```rust
  #[allow(unused)]
  let x = 42;
  
  #[allow(unused_variables)]
  fn foo(unused_param: i32) { }
  
  #[allow(dead_code)]
  fn never_called() { }
  ```

* Per file or module: put an inner attribute at the top, the `!` applies it to the enclosing item.

  ```rust
  #![allow(unused)]
  // rest of the file module
  ```

* For the entire crate: same as above, but put it in main.rs or lib.rs.

  ```rust
  #![allow(unused)]
  // rest of main.rs or lib.rs
  ```

* Via Cargo.toml: Will also apply to the entire crate.

  ```toml
  [lints.rust]
  dead_code = "allow"
  unused_variables = "allow"
  ```

* Individual unused bindings: Compiler will treat anything prefixed with `_` as unused.

  ```rust
  let _x = compute_something();  // no warning
  fn foo(_unused: i32) { }  // no warning
  ```

### Generating Random Values

Add the `rand` crate:

```shell
cargo add rand
```

or if I am in a notebook, then use the magic command `:dep`

```
:dep rand = "0.9"
```

```rust
use rand::Rng;

let mut rng = rand::rng();

// Generate any integer
let n: u32 = rng.random();
println!("{n}");

// Generate an integer in a range
let dice = rng.random_range(1..=6);
println!("{dice}");

let f: f32 = rng.random();
println!("{f}");

let b: bool = rng.random();
println!("{b}");
```

