# Mutability

Variables are immutabe by default. But I can change that by explicitly declaring the variable as a mutable variable.

```rust
let x = 10;
x += 1;  // ERROR: Cannot assign twice to immutable variable `x`

let mut y = 10;
y += 1;  // y = 11
```

The mutability of the object is deep.

```rust
#[derive(Debug)]
// derive(Debug) gives the struct printability
struct Cookie {
    flavor: String,
    calories: i32
}

#[derive(Debug)]
struct CookieJar {
    num_cookies: i32,
    cookie: Cookie
}

let jar = CookieJar {
    num_cookies: 10,
    cookie: Cookie { flavor: String::from("Chocolate Chip"), calories: 200 }
};
println!("{jar:?}");
jar.cookie.calories = 280;  
// [E0594] Error: cannot assign to `jar.cookie.calories`, as `jar` is not declared as mutable
```

